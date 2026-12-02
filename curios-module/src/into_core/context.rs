use {
    super::{
        Consulted, Found, Held, Lookup, PublicInterface, Reach, Reached, Scoped, Shared, carriers,
        named, out_of_reach, unresolved,
    },
    crate::{Error, OrderedMap},
    curios_common::{Entropy, Mount, Qualifier, Span, SyntaxRegistry, nearest},
    curios_surface::{Label, Name},
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet, HashMap, HashSet},
        rc::Rc,
    },
};

#[cfg(any(test, feature = "test-support"))]
mod test_support;

/// One `use` selector or glob as resolution met it: what it imports, whether it re-exports, and whether any reference resolved through it — the fact the `unused-import` lint reads. Shared across the unit's contexts as the import table is, since a lint is about the unit.
pub struct UseSite {
    /// The module body the `use` is written in.
    pub body: Qualifier,
    /// The `use` declaration it is part of, whole: the text its lint stands in.
    pub line: Option<Span>,
    /// What its lint underlines in that text.
    pub span: Option<Span>,
    pub what: UseSiteKind,
    /// A `pub use` is a re-export, which is its own use.
    pub exported: bool,
    pub used: bool,
}

pub enum UseSiteKind {
    Selector(Label),
    /// The glob's path as written, `/std/*`, for the message.
    Glob(String),
}

/// Where a unit's source declarations lie, as its lowering finds them, and the text of the one being lowered: what turns a written span into the extent a Core term holds (`curios_core::Extent`). The unit's, shared across nested contexts like its counters.
#[derive(Default)]
pub struct Anchoring {
    anchors: RefCell<curios_core::Anchors>,
    /// `None` between declarations, and within one that was built rather than written: a term lowered then holds no position.
    within: RefCell<Option<curios_core::Within>>,
    /// What the declaration being lowered has asked of its scope and reported so far.
    journal: RefCell<Journal>,
    /// Whether the bindings a resolution reads are recorded: not while a trace is asked again, whose declaration keeps its record or is lowered and records anew, nor while the `use` declarations of a module whose record stands are resolved.
    quiet: Cell<bool>,
}

impl Anchoring {
    /// Begin a declaration: its text and its journal start empty, and the anchors, which are the unit's, stay. Every field is named, as [`Declaring::begin`] names its own.
    fn begin(&self) {
        let Self {
            anchors: _,
            within,
            journal,
            quiet: _,
        } = self;

        *within.borrow_mut() = None;
        *journal.borrow_mut() = Journal::default();
    }
}

/// Where a written `Sort` stands, as far as whether a caller can state it goes.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum SortSite {
    /// The signature of a top-level `let`, `induct` or `struct`, which each use reads and states the sort of.
    Signature,
    /// A term no caller reads a sort off: a body, a test, a foreign declaration.
    #[default]
    Body,
    /// A definition local to another, whose every use is inside one declaration.
    Local,
    /// A `concept`, whose members a witness is found for by the key its signature spells.
    Concept,
    /// A `satisfy` declaration, found by its key and written by no caller.
    Witness,
}

impl SortSite {
    /// What a `Sort` refused here is told it stands in: `None` where it is taken.
    fn refused(self) -> Option<&'static str> {
        match self {
            SortSite::Signature => None,
            SortSite::Body => Some("a body"),
            SortSite::Local => Some("a local definition"),
            SortSite::Concept => Some("a concept"),
            SortSite::Witness => Some("a witness"),
        }
    }
}

/// The `Sort`s the declaration being lowered has written, and whether one may be written where its lowering stands.
#[derive(Default)]
pub struct WrittenSorts {
    /// Where each was written, by the id of its quality, from zero for each declaration.
    seeds: RefCell<Vec<Option<curios_core::WrittenSort>>>,
    /// The quality of each written `Sort`, by its span: one written `Sort` is one quality however many times its text is lowered.
    allocations: RefCell<HashMap<Span, curios_core::QualityMetaId>>,
    site: Cell<SortSite>,
}

impl WrittenSorts {
    /// Begin a declaration with nothing written, every field named as [`Declaring::begin`] names its own.
    fn begin(&self) {
        let Self {
            seeds,
            allocations,
            site,
        } = self;

        seeds.borrow_mut().clear();
        allocations.borrow_mut().clear();
        site.set(SortSite::default());
    }
}

/// What a declaration's lowering asked of its scope and wrote beside its items, since [`Context::begin_declaration`]: what is recorded of it beside its items.
#[derive(Default)]
pub struct Journal {
    /// Every name it resolved through its scope, with what its door answered of each, in the order it asked.
    pub trace: curios_core::Trace<Lookup, Found>,
    /// Every path it walked to a segment before a name's last, with what the walk reached there.
    pub walked: curios_core::Trace<Lookup, Reached>,
    /// Every binding resolving those names read, as each was read — see [`Consulted`]. What a `use` declaration's resolution read too, where it is the one being resolved.
    pub consulted: Vec<Consulted>,
    /// The names it recorded an import scope for.
    pub scoped: Vec<curios_core::Global>,
    /// Whether a name it wrote resolved to nothing. Elaboration refuses such a declaration, and no later lowering keeps what it lowered to.
    pub unbound: bool,
}

impl Anchoring {
    /// Where each declaration this lowering reached lies.
    pub fn into_anchors(self) -> curios_core::Anchors {
        self.anchors.into_inner()
    }

    /// The span `extent` lies on, among the declarations this lowering has reached.
    pub fn resolved(&self, extent: &curios_core::Extent) -> Option<Span> {
        self.anchors.borrow().resolve(extent)
    }

    /// Where `name` was written, among the declarations this lowering has reached.
    pub fn label(&self, name: &curios_core::Global) -> Option<Span> {
        curios_core::Anchors::label(&[&self.anchors.borrow()], name)
    }

    /// Record that `name` was written at `label`: where a report about it is placed when nothing in it is.
    pub fn name(&self, name: curios_core::Global, label: curios_core::Extent) {
        self.anchors.borrow_mut().name(name, label);
    }

    /// Record that the structure `structure` wrote its labelled fields at `fields` ([`curios_core::Anchors::name_fields`]).
    pub fn name_fields(
        &self,
        structure: curios_core::Global,
        fields: Vec<(String, curios_core::Extent)>,
    ) {
        self.anchors.borrow_mut().name_fields(structure, fields);
    }

    /// The extent of `at` in `line`, a line of `module` that declares no item — a `use` declaration, or the name a `mod` line gives — sited as a text of the module's namespace for the report that stands on it.
    pub fn line(&self, module: Qualifier, line: &Span, at: &Span) -> Option<curios_core::Extent> {
        let anchor = curios_core::Anchor::of(curios_core::Anchored::Namespace(module));

        self.anchors.borrow_mut().site(anchor, line).extent(at)
    }

    /// Forget every namespace text no lint stands in, `placed` being where each stands: one sited for a lint this lowering no longer finds, or kept from a baseline whose line is gone. A namespace text is sited for a report and kept for as long as a lint stands in it.
    pub fn keep_lines(&self, placed: impl IntoIterator<Item = curios_core::Extent>) {
        let placed = placed
            .into_iter()
            .map(|at| (at.anchor, at.stamp))
            .collect::<HashSet<_>>();
        let mut anchors = self.anchors.borrow_mut();
        let stale = anchors
            .texts()
            .map(|(key, _)| key)
            .filter(|key| {
                matches!(key.0.anchored(), curios_core::Anchored::Namespace(_))
                    && !placed.contains(key)
            })
            .collect::<Vec<_>>();
        for (anchor, stamp) in stale {
            anchors.forget_text(anchor, stamp);
        }
    }
}

#[derive(Clone)]
pub struct FlatLet {
    pub name: curios_core::Global,
    pub kind: curios_core::DefinitionKind,
    /// Where the definition's name was written: what the `unused-declaration` lint underlines, and where a report about the definition is placed when it holds no position of its own. A test's is its name, and a witness's the concept application its `satisfy` states. `None` for one that was built rather than written, a `foreign` row the prelude synthesized among them, and for one a later lowering keeps, whose place was taken where it was lowered.
    pub span: Option<Span>,
    pub island: Qualifier,
    pub type_: curios_core::Term,
    pub body: curios_core::Term,
}

impl FlatLet {
    pub fn into_core(self) -> curios_core::Definition {
        curios_core::Definition {
            island: self.island,
            name: self.name,
            kind: self.kind,
            universe_context: curios_core::UniverseContext::empty(),
            // Lowering cannot know this. Elaboration computes the definition's totality over its final terms, as its item is published, and writes it here.
            // Nor this: elaboration states it as the item is published, with its binders' marks.
            proof: false,
            value_sort: None,
            type_: self.type_,
            body: self.body,
        }
    }

    /// Whether this definition's type or body names the definition itself — what makes a lone `let` the recursive group of one the certifier needs it to be.
    pub fn mentions_itself(&self) -> bool {
        self.type_.mentions_declaration(&self.name) || self.body.mentions_declaration(&self.name)
    }
}

/// One name a nominal declaration declares a former under, as the lowering holds it: its entry, and where it and the names it declares beside its former were written.
#[derive(Clone)]
pub struct FlatNominal {
    pub name: curios_core::Global,
    pub entry: curios_core::Nominal,
    /// Where the declaration's name was written: what the `unused-declaration` lint underlines. `None` for one a later lowering keeps, whose place was taken where it was lowered.
    pub span: Option<Span>,
    /// The names it declares beside its former, each with where it was written: a concept's methods and a family's constructors. Empty for one a later lowering keeps.
    pub members: Vec<(curios_core::Global, Option<Span>)>,
    /// A structure's labelled fields, each with where it was written. Empty for anything else, and for one a later lowering keeps.
    pub fields: Vec<(String, Option<Span>)>,
}

impl FlatNominal {
    /// Its former, as its entry makes it ([`curios_core::Made::former`]).
    pub fn former(&self) -> curios_core::Made {
        curios_core::Made::former(self.name, self.entry.module(), &self.entry)
    }
}

#[derive(Clone)]
pub enum FlatItem {
    Let(FlatLet),
    Rec(Vec<FlatLet>),
    /// A recursive group taken from a baseline as it was closed: no member's terms are opened again, and what the unit-wide passes read of it was taken where it was lowered.
    Kept(curios_core::RecItem),
    /// A nominal declaration: each name of one `induct`, `struct` or `concept` item with its entry, in declaration order.
    Nominal(Vec<FlatNominal>),
}

impl FlatItem {
    /// Every name the item declares, as its Core item will ([`curios_core::Item::declared_names`]): each definition's or former's, then each family's constructors, which its entry names.
    pub fn names(&self) -> Vec<curios_core::Global> {
        let constructors = self.nominals().iter().flat_map(|nominal| {
            let (
                curios_core::Nominal::Inductive(declaration),
                curios_core::Global::Authored(owner),
            ) = (&nominal.entry, nominal.name)
            else {
                return Vec::new();
            };
            declaration
                .constructors()
                .iter()
                .map(|(tag, _)| curios_core::Global::Authored(owner.with(tag.as_str())))
                .collect()
        });

        self.declared()
            .map(|(name, _, _)| name)
            .chain(constructors)
            .collect()
    }

    /// The names of a nominal declaration with their entries: none for an item of definitions.
    pub fn nominals(&self) -> &[FlatNominal] {
        match self {
            FlatItem::Nominal(nominals) => nominals,
            FlatItem::Let(_) | FlatItem::Rec(_) | FlatItem::Kept(_) => &[],
        }
    }

    /// Where each name [`FlatItem::declared`] lists of a definition or a former the walk lowered was written: none of a group kept closed.
    pub fn spans(&self) -> Vec<Option<&Span>> {
        self.lets()
            .iter()
            .map(|let_| let_.span.as_ref())
            .chain(self.nominals().iter().map(|nominal| nominal.span.as_ref()))
            .collect()
    }

    /// The item's definitions as the walk lowered them: one for a `let`, every one of a group, and none of a group kept closed or of a nominal declaration.
    pub fn lets(&self) -> &[FlatLet] {
        match self {
            FlatItem::Let(let_) => std::slice::from_ref(let_),
            FlatItem::Rec(lets) => lets.as_slice(),
            FlatItem::Kept(_) | FlatItem::Nominal(_) => &[],
        }
    }

    /// [`FlatItem::lets`], to rename a member.
    pub fn lets_mut(&mut self) -> &mut [FlatLet] {
        match self {
            FlatItem::Let(let_) => std::slice::from_mut(let_),
            FlatItem::Rec(lets) => lets.as_mut_slice(),
            FlatItem::Kept(_) | FlatItem::Nominal(_) => &mut [],
        }
    }

    /// Each definition of the item, or each name its declaration declares a former under: its name, what it is declared as and the module declaring it.
    pub fn declared(
        &self,
    ) -> impl Iterator<Item = (curios_core::Global, curios_core::Declared, Qualifier)> {
        let kept = match self {
            FlatItem::Kept(rec) => Some(rec),
            FlatItem::Let(_) | FlatItem::Rec(_) | FlatItem::Nominal(_) => None,
        };
        let kept = kept.into_iter().flat_map(|rec| {
            rec.exports()
                .iter()
                .enumerate()
                .map(move |(member, definition)| {
                    let type_ = rec.group().member_type(member);
                    (
                        definition.name,
                        definition.kind.declared(&type_),
                        definition.island,
                    )
                })
        });

        self.lets()
            .iter()
            .map(|let_| (let_.name, let_.kind.declared(&let_.type_), let_.island))
            .chain(kept)
            .chain(self.nominals().iter().map(|nominal| {
                (
                    nominal.name,
                    nominal.entry.declared(),
                    nominal.entry.module(),
                )
            }))
    }

    /// Every declaration this item names — the reachability prune's edges (see [`FlatItem::names`]). Locals are dropped: an item's binders are its own business, and reachability is a question about definitions.
    pub fn declarations_named(&self) -> HashSet<curios_core::Global> {
        let formers = self
            .nominals()
            .iter()
            .map(FlatNominal::former)
            .collect::<Vec<_>>();

        self.lets()
            .iter()
            .map(|let_| (&let_.type_, &let_.body))
            .chain(formers.iter().map(|former| (&former.type_, &former.body)))
            .flat_map(|(type_, body)| named(type_).chain(named(body)))
            .collect()
    }

    /// The item, a group closed over locals its declaration's lowering never minted, as `minted` records it.
    pub fn into_core(self, minted: &curios_core::Minted) -> curios_core::Item {
        match self {
            FlatItem::Let(let_) => curios_core::Item::Let(Box::new(let_.into_core())),
            FlatItem::Kept(rec) => curios_core::Item::Rec(rec),
            FlatItem::Nominal(nominals) => curios_core::Item::Nominal(curios_core::Nominals::new(
                nominals
                    .into_iter()
                    .map(|nominal| (nominal.name, nominal.entry))
                    .collect(),
            )),
            FlatItem::Rec(items) => {
                let floor = items
                    .iter()
                    .map(|let_| minted.of(&let_.name).binders)
                    .max()
                    .unwrap_or(0);

                curios_core::Item::Rec(group(items, floor))
            }
        }
    }
}

/// The group `items` are. Each member's written name stays as written in its siblings' terms and its own, its place kept for whatever reads the lowered text; elaboration, which knows the group, binds it. So the group's binder is named by nothing yet, and closes over locals counted from `floor`, what the declaration's lowering minted: a name that resolved to nothing lowers to a local below it, which the group would otherwise take for one of its members.
fn group(items: Vec<FlatLet>, floor: u64) -> curios_core::RecItem {
    curios_core::RecItem::new(
        items
            .into_iter()
            .zip(floor..)
            .map(|(let_, index)| {
                let hint = let_.name.qualifier().map(Qualifier::last);
                (curios_core::Free::local(index, hint), let_.into_core())
            })
            .collect(),
    )
}

// The direct interface of a module: every declared label (public *and* private) in each namespace, with its visibility. This is the per-module body view used for lexical scope during elaboration, and to tell private from absent when a public lookup misses.
#[derive(Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum ChildInfo {
    Ordinary {
        vis_pub: bool,
    },
    InductConstructors {
        vis_pub: bool,
        rep_pub: bool,
    },
    /// A concept's namespace, whose bindings are its methods: a name resolved into it is the concept's field, and no declaration.
    ConceptMethods {
        vis_pub: bool,
    },
}

impl ChildInfo {
    fn is_public(self) -> bool {
        match self {
            ChildInfo::Ordinary { vis_pub } | ChildInfo::ConceptMethods { vis_pub } => vis_pub,
            ChildInfo::InductConstructors { vis_pub, rep_pub } => vis_pub && rep_pub,
        }
    }

    fn is_opaque_constructor_namespace(self) -> bool {
        matches!(self, ChildInfo::InductConstructors { rep_pub: false, .. })
    }
}

#[derive(Clone, PartialEq)]
#[curios_archive::archived]
pub struct ModuleInfo {
    #[archived_with(OrderedMap)]
    children: HashMap<String, ChildInfo>,
    #[archived_with(OrderedMap)]
    bindings: HashMap<String, bool>,
    /// The names this module's tests take, in declaration order. Nothing resolves to a test, so none is a binding, but a test's path is its report line and what a filter selects, so its name is as unique among the module's declarations as a binding's.
    tests: Vec<String>,
}

/// The concept and the field `target` names where it is one of a concept's methods: a binding of the namespace the concept's module declares for it ([`ChildInfo::ConceptMethods`]), the module's table read through `module`.
pub fn concept_method<'t>(
    target: &Qualifier,
    module: impl Fn(&Qualifier) -> Option<&'t ModuleInfo>,
) -> Option<(curios_core::Global, String)> {
    // A name of the root's own is no method: a method stands in its concept's namespace, below the module declaring it.
    if target.is_single() {
        return None;
    }
    let namespace = target.without_last();
    module(&namespace.without_last())?
        .is_concept_child(namespace.last())
        .then(|| {
            (
                curios_core::Global::Authored(namespace),
                target.last().to_string(),
            )
        })
}

/// Whether every `mod` line from `root` down to `module`, a module within it, is written `pub`, each module's table read through `info`: whether whoever may name `root` reaches the module, which is what a documentation page is made for.
pub fn reached_from<'t>(
    root: &Qualifier,
    module: &Qualifier,
    info: impl Fn(&Qualifier) -> Option<&'t ModuleInfo>,
) -> bool {
    let mut current = *root;

    module.segments()[root.segments().len()..]
        .iter()
        .all(|segment| {
            let public = info(&current).and_then(|info| info.get_child(segment)) == Some(true);
            current = current.with(segment);

            public
        })
}

/// How a module declares a label, as a step of a path reads it: a child module, or a binding, each with its visibility.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Declares {
    Child(ChildInfo),
    Binding(bool),
}

impl Declares {
    /// Whether this is a concept's namespace, whose bindings are its methods.
    pub(super) fn is_concept_methods(self) -> bool {
        matches!(self, Declares::Child(ChildInfo::ConceptMethods { .. }))
    }
}

impl ModuleInfo {
    /// How this module declares `label`: a binding where `binding`, and a child module otherwise.
    pub(super) fn declares(&self, label: &str, binding: bool) -> Option<Declares> {
        match binding {
            true => self.bindings.get(label).copied().map(Declares::Binding),
            false => self.children.get(label).copied().map(Declares::Child),
        }
    }

    pub(super) fn new() -> Self {
        Self {
            children: HashMap::new(),
            bindings: HashMap::new(),
            tests: Vec::new(),
        }
    }

    pub(super) fn insert_child(&mut self, label: &Label, vis_pub: bool) -> Result<(), Error> {
        if self.children.contains_key(label.as_str()) {
            return Err(duplicate(label));
        }

        self.children
            .insert(label.to_string(), ChildInfo::Ordinary { vis_pub });
        Ok(())
    }

    pub(super) fn insert_induct_child(
        &mut self,
        label: &Label,
        vis_pub: bool,
        rep_pub: bool,
    ) -> Result<(), Error> {
        if self.children.contains_key(label.as_str()) {
            return Err(duplicate(label));
        }

        self.children.insert(
            label.to_string(),
            ChildInfo::InductConstructors { vis_pub, rep_pub },
        );
        Ok(())
    }

    pub(super) fn insert_binding(&mut self, label: &Label, vis_pub: bool) -> Result<(), Error> {
        self.take(label)?;
        self.bindings.insert(label.to_string(), vis_pub);
        Ok(())
    }

    /// Take `label` for a test, which binds nothing.
    pub(super) fn insert_test(&mut self, label: &Label) -> Result<(), Error> {
        self.take(label)?;
        self.tests.push(label.to_string());
        Ok(())
    }

    // Refuse `label` where a binding or a test of this module already has it: the names a module's declarations take are one set.
    fn take(&self, label: &Label) -> Result<(), Error> {
        let taken = self.bindings.contains_key(label.as_str())
            || self.tests.iter().any(|test| test == label.as_str());
        match taken {
            true => Err(duplicate(label)),
            false => Ok(()),
        }
    }

    /// Declare `label` as a concept's namespace, the child its methods bind in.
    pub(super) fn insert_concept_child(
        &mut self,
        label: &Label,
        vis_pub: bool,
    ) -> Result<(), Error> {
        if self.children.contains_key(label.as_str()) {
            return Err(duplicate(label));
        }

        self.children
            .insert(label.to_string(), ChildInfo::ConceptMethods { vis_pub });
        Ok(())
    }

    /// Whether the child `label` is a concept's namespace, whose bindings are its methods.
    pub(super) fn is_concept_child(&self, label: &str) -> bool {
        self.declares(label, false)
            .is_some_and(Declares::is_concept_methods)
    }

    pub(crate) fn get_child(&self, label: &str) -> Option<bool> {
        self.children.get(label).copied().map(ChildInfo::is_public)
    }

    pub(super) fn is_opaque_constructor_child(&self, label: &str) -> bool {
        self.children
            .get(label)
            .copied()
            .is_some_and(ChildInfo::is_opaque_constructor_namespace)
    }

    pub(crate) fn get_binding(&self, label: &str) -> Option<bool> {
        self.bindings.get(label).copied()
    }

    /// Every declared child module with its own visibility bit, for the audience fixed point — which needs the private ones too, since they are visible within this module's subtree.
    pub(super) fn children(&self) -> impl Iterator<Item = (&str, bool)> {
        self.children
            .iter()
            .map(|(label, info)| (label.as_str(), info.is_public()))
    }

    /// Every declared binding with its own visibility bit. See [`Self::children`].
    pub(super) fn bindings(&self) -> impl Iterator<Item = (&str, bool)> {
        self.bindings
            .iter()
            .map(|(label, vis_pub)| (label.as_str(), *vis_pub))
    }

    pub(super) fn public_children(&self) -> Vec<String> {
        self.children
            .iter()
            .filter(|(_, info)| info.is_public())
            .map(|(label, _)| label.clone())
            .collect()
    }

    pub(super) fn public_bindings(&self) -> Vec<String> {
        self.bindings
            .iter()
            .filter(|(_, vis_pub)| **vis_pub)
            .map(|(label, _)| label.clone())
            .collect()
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UseResolved {
    module: Option<Qualifier>,
    binding: Option<Qualifier>,
}

/// What the declaration being lowered mints from and has written of universes and sorts: everything that begins afresh where a source declaration does ([`Context::begin_declaration`]). No term in scope carries a local, a metavariable or a universe metavariable — a stored unit is refused one — so nothing minted here can alias an identity already there, and what a declaration mints depends on nothing compiled or written before it.
pub struct Declaring {
    // `Cell`-backed, as every counter here is, so it survives `Lowerer`'s immutable `&Context` borrow.
    metavars: Entropy<usize>,
    universes: Entropy<usize>,
    // Every binder identity a lowered term closes over. Threaded (not a process-global atomic) for determinism: two runs over the same source must mint the same identities, or terms that should be equal would differ.
    binders: Entropy,
    // The seed table of the declaration being lowered, from index zero, in step with `universes`.
    universe_seeds: RefCell<Vec<curios_core::UniverseSeed>>,
    universe_allocations: RefCell<HashMap<Span, curios_core::UniverseMetaId>>,
    // The `Sort`s the declaration being lowered wrote — see `WrittenSorts`.
    sorts: WrittenSorts,
    // Every name the declaration being lowered wrote that resolved to nothing, keyed by the binder identity it lowered to, with why: `curios-elab` reports the unbound binder, and this is what its report says. The declaration's, since a binder's identity is.
    unbound: RefCell<BTreeMap<curios_core::Free, curios_core::Unresolved>>,
    // Every written site of the declaration being lowered no written name reads: what `curios-elab` decides the binder lints from. The declaration's, since a written binder's place is.
    unread: RefCell<Vec<curios_core::Unread>>,
    // Where every written binder of the declaration being lowered stands, read or not, and what it binds: what a place answers it is bound at, and answers it as. The declaration's, as its unread sites are.
    written: RefCell<
        Vec<(
            curios_core::WrittenBinder,
            curios_core::Extent,
            curios_core::Binds,
        )>,
    >,
    // Every written binder of the declaration being lowered that states no type where its form takes one. The declaration's, as its written binders are.
    untyped: RefCell<Vec<curios_core::WrittenBinder>>,
    // Every use of a written binder of the declaration being lowered that hides what the module's scope binds under its name. The declaration's, as its written binders are.
    hides: RefCell<Vec<curios_core::Hiding>>,
    // Where each bare name of the declaration being lowered is written that the module's scope resolved. The declaration's, as its hiding uses are.
    bare: RefCell<Vec<curios_core::Extent>>,
    // Every name the declaration being lowered resolved into a node rather than a term, where it is written. The declaration's, as its written binders are.
    named: RefCell<Vec<(curios_core::Extent, curios_core::Global)>>,
    // Every segment of a path the declaration being lowered writes that reaches a module, where it is written. The declaration's, as its written binders are.
    modules: RefCell<Vec<(curios_core::Extent, Qualifier)>>,
    // Where every contextual word that opened a member of the declaration being lowered stands. The declaration's, as its written binders are.
    words: RefCell<Vec<curios_core::Extent>>,
    // The lints the lowering of the declaration being lowered decided, its last fact being the text as written. The declaration's, as its unread sites are.
    lints: RefCell<Vec<curios_core::Lint>>,
}

impl Declaring {
    /// Begin afresh. Every field is named, so one added later does not compile until this says what beginning a declaration does to it.
    fn begin(&self) {
        let Self {
            metavars,
            universes,
            binders,
            universe_seeds,
            universe_allocations,
            sorts,
            unbound,
            unread,
            written,
            untyped,
            hides,
            bare,
            named,
            modules,
            words,
            lints,
        } = self;

        metavars.reset();
        universes.reset();
        binders.reset();
        universe_seeds.borrow_mut().clear();
        universe_allocations.borrow_mut().clear();
        sorts.begin();
        unbound.borrow_mut().clear();
        unread.borrow_mut().clear();
        written.borrow_mut().clear();
        untyped.borrow_mut().clear();
        hides.borrow_mut().clear();
        bare.borrow_mut().clear();
        named.borrow_mut().clear();
        modules.borrow_mut().clear();
        words.borrow_mut().clear();
        lints.borrow_mut().clear();
    }
}

impl Shared {
    /// Nothing lowered yet: every counter at zero and every table empty.
    pub fn new() -> Self {
        Self {
            declaring: Declaring {
                metavars: Entropy::new(),
                universes: Entropy::new(),
                binders: Entropy::new(),
                universe_seeds: RefCell::default(),
                universe_allocations: RefCell::default(),
                sorts: WrittenSorts::default(),
                unbound: RefCell::default(),
                unread: RefCell::default(),
                written: RefCell::default(),
                untyped: RefCell::default(),
                hides: RefCell::default(),
                bare: RefCell::default(),
                named: RefCell::default(),
                modules: RefCell::default(),
                words: RefCell::default(),
                lints: RefCell::default(),
            },
            universe_role: Cell::new(curios_core::UniverseRole::Flexible),
            minted: RefCell::default(),
            witnesses: RefCell::default(),
            imports: RefCell::default(),
            sites: RefCell::default(),
            reached: RefCell::default(),
            anchoring: Anchoring::default(),
            closed: RefCell::default(),
        }
    }

    /// Every module body this lowering walked.
    pub fn closed(&self) -> Vec<Qualifier> {
        self.closed.borrow().iter().copied().collect()
    }

    /// What a unit lowered over `baseline` starts from: what the baseline minted, its import scopes and where its declarations lie, which the lowering changes where it lowers a declaration again, and [`Shared::settle`] where it takes one away.
    pub fn over(baseline: &crate::PreparedText) -> Self {
        let shared = Self::new();
        *shared.minted.borrow_mut() = (**baseline.minted()).clone();
        *shared.imports.borrow_mut() = baseline.imports().clone();
        *shared.anchoring.anchors.borrow_mut() = baseline.anchors().clone();

        shared
    }

    /// Take out of what a unit lowered over a baseline started from what the baseline holds and the unit does not: each kept witness named otherwise is minted under the name it takes now, and every name `dropped`, every text `gone` and every module body of `removed`, which the unit no longer declares, is forgotten.
    pub fn settle(
        &self,
        renamed: &[(curios_core::Global, curios_core::Global)],
        dropped: &BTreeSet<curios_core::Global>,
        gone: &[(curios_core::Anchor, u32)],
        removed: &[Qualifier],
    ) {
        let mut minted = self.minted.borrow_mut();
        for (then, now) in renamed {
            minted.rename(then, *now);
        }
        let mut imports = self.imports.borrow_mut();
        let mut anchors = self.anchoring.anchors.borrow_mut();
        for name in dropped {
            minted.forget(name);
            imports.forget(name);
            anchors.unname(name);
        }
        for (anchor, stamp) in gone {
            anchors.forget_text(*anchor, *stamp);
        }
        for body in removed {
            imports.hold(*body, Vec::new());
            imports.hold_lines(*body, Vec::new());
        }
    }
}

// The per-body elaboration context. `table`/`public` are frozen interface views, shared read-only across all nested contexts. `qualifiers`/`bindings` are the lexical scope of the module body being elaborated, populated source-ordered by declarations and `use` imports.
pub struct Context<'a> {
    prefix: Qualifier,
    // Every prefix this compilation mounts and which of them this unit may name — see `super::Reach`. Shared read-only by every nested context, like `table`/`public`: which mount owns a module is `Mount::owning` over its qualifier, so nesting carries nothing about roots and nothing re-derives one from a string.
    reach: Reach<'a>,
    table: &'a Scoped<'a, ModuleInfo>,
    public: &'a Scoped<'a, PublicInterface>,
    qualifiers: HashMap<String, Qualifier>,
    bindings: HashMap<String, Qualifier>,
    // What the unit's lowering writes and mints from, shared with every nested context — see `Shared`.
    shared: &'a Shared,
    // The scope is this body's alone: `use` binds from its position to the end of the body it is written in, and a nested body starts empty, so `in_scope` is per context, and an item records how much of it stands before it.
    in_scope: Vec<curios_core::Import>,
    // What this body's `use` and `mod` lines name, where they write it, in the order they are written: the body's alone, as its scope is.
    lines: Vec<curios_core::LineName>,
    // Per lexical scope, the site each imported label came through — a reference resolving through a label marks its site used. Declarations enter `bindings` and `qualifiers` without a site, so nothing marks for them.
    current_site: Option<usize>,
    binding_sites: HashMap<String, usize>,
    qualifier_sites: HashMap<String, usize>,
    // Where each qualifier and each binding of this scope was claimed, for the claims a place was written for: what a second claim of the label is shown.
    qualifier_claims: HashMap<String, Span>,
    binding_claims: HashMap<String, Span>,
    syntax: &'a SyntaxRegistry,
}

impl<'a> Context<'a> {
    pub fn new(
        table: &'a Scoped<'a, ModuleInfo>,
        public: &'a Scoped<'a, PublicInterface>,
        reach: Reach<'a>,
        shared: &'a Shared,
        syntax: &'a SyntaxRegistry,
    ) -> Context<'a> {
        Context {
            prefix: Qualifier::empty(),
            reach,
            table,
            public,
            qualifiers: HashMap::new(),
            bindings: HashMap::new(),
            shared,
            in_scope: Vec::new(),
            lines: Vec::new(),
            current_site: None,
            binding_sites: HashMap::new(),
            qualifier_sites: HashMap::new(),
            qualifier_claims: HashMap::new(),
            binding_claims: HashMap::new(),
            syntax,
        }
    }

    pub fn nested(&self, label: &str) -> Context<'a> {
        Context {
            prefix: self.prefix.with(label),
            reach: self.reach,
            table: self.table,
            public: self.public,
            qualifiers: HashMap::new(),
            bindings: HashMap::new(),
            shared: self.shared,
            in_scope: Vec::new(),
            lines: Vec::new(),
            current_site: None,
            binding_sites: HashMap::new(),
            qualifier_sites: HashMap::new(),
            qualifier_claims: HashMap::new(),
            binding_claims: HashMap::new(),
            syntax: self.syntax,
        }
    }

    /// Record `sites` of the declaration being lowered as ones no written name reads, beside what it minted.
    pub fn unread(&self, sites: impl IntoIterator<Item = curios_core::Unread>) {
        self.shared.declaring.unread.borrow_mut().extend(sites);
    }

    /// Record where each of `binders`, written binders of the declaration being lowered, stands, beside what it minted.
    pub fn written(
        &self,
        binders: impl IntoIterator<
            Item = (
                curios_core::WrittenBinder,
                curios_core::Extent,
                curios_core::Binds,
            ),
        >,
    ) {
        self.shared.declaring.written.borrow_mut().extend(binders);
    }

    /// Record `binders`, written binders of the declaration being lowered, as ones that state no type where their form takes one, beside what it minted.
    pub fn untyped(&self, binders: impl IntoIterator<Item = curios_core::WrittenBinder>) {
        self.shared.declaring.untyped.borrow_mut().extend(binders);
    }

    /// Record where `word`, a contextual word that opened a member of the declaration being lowered, was read, beside what it minted, once however often its text is lowered — an arm's body is lowered once for each of its alternatives: nothing for one that lies in no text of it.
    pub fn word(&self, word: &Span) {
        let Some(extent) = self.extent(word) else {
            return;
        };
        let mut words = self.shared.declaring.words.borrow_mut();
        if !words.contains(&extent) {
            words.push(extent);
        }
    }

    /// Record `hiding`, a use of a written binder of the declaration being lowered that hides what the module's scope binds under its name, beside what it minted.
    pub fn hiding(&self, hiding: curios_core::Hiding) {
        self.shared.declaring.hides.borrow_mut().push(hiding);
    }

    /// Record that the declaration being lowered names `name` at `at` by a node no lowered term holds the place of ([`curios_core::Mints::named`]).
    pub fn named(&self, at: curios_core::Extent, name: curios_core::Global) {
        self.shared.declaring.named.borrow_mut().push((at, name));
    }

    /// Record `lint`, which the lowering decided of the declaration being lowered ([`curios_core::Mints::lints`]).
    pub fn lint(&self, lint: curios_core::Lint) {
        self.shared.declaring.lints.borrow_mut().push(lint);
    }

    /// Open the `use` site every label imported until [`Self::close_site`] is credited to.
    pub fn open_site(&mut self, site: UseSite) {
        let mut sites = self.shared.sites.borrow_mut();
        sites.push(site);
        self.current_site = Some(sites.len() - 1);
    }

    pub fn close_site(&mut self) {
        self.current_site = None;
    }

    /// A reference resolved through the binding `label` brought into this scope: its `use`, if one did, is used.
    pub fn note_binding_use(&self, label: &str) {
        if let Some(&site) = self.binding_sites.get(label) {
            self.shared.sites.borrow_mut()[site].used = true;
        }
    }

    // Record where the declaration being lowered writes the bare name `name`, which the module's scope resolved ([`curios_core::Mints::bare`]), where what a resolution reads is recorded.
    fn note_bare(&self, name: &Name) {
        if self.shared.anchoring.quiet.get() {
            return;
        }
        if let Some(at) = name.span().and_then(|span| self.extent(span)) {
            let mut bare = self.shared.declaring.bare.borrow_mut();
            if !bare.contains(&at) {
                bare.push(at);
            }
        }
    }

    fn note_qualifier_use(&self, label: &str) {
        if let Some(&site) = self.qualifier_sites.get(label) {
            self.shared.sites.borrow_mut()[site].used = true;
        }
    }

    /// A reference was *written* as `name`: the mount its written path lies in is reached — the one its head names for an absolute path, and for a relative one the one its head lies in where this body binds it, since every mount is one segment and owns what lies under it. The entry's empty prefix owns every name nothing else claims, and is recorded like any other; the consumer knows which prefixes it asked about.
    ///
    /// **The path the reader wrote, never the one it resolved to.** A re-export means the two differ: `/b/m` may be `pub use /c/{mod m}`, so resolving `use /b/m/{x}` lands in `/c`, and a record of the *target* would say the program never reached `/b`, the one dependency it names. What a declared dependency is answerable to is what the reader spelled, which is also the only thing they can change.
    fn note_written(&self, name: &Name) {
        let root = match name.is_abs() {
            true => Qualifier::from([name.head()]),
            false => self.prefix.with(name.head()),
        };
        if let Some(mount) = Mount::owning(self.reach.mounts(), &root) {
            self.consult(|| Consulted::Mount(mount.prefix));
            self.shared.reached.borrow_mut().insert(mount.prefix);
        }
    }

    /// Note that resolving a name read what `consulted` makes, found or not: made only where it is recorded, a path being interned to name it.
    fn consult(&self, consulted: impl FnOnce() -> Consulted) {
        if self.shared.anchoring.quiet.get() {
            return;
        }
        self.shared
            .anchoring
            .journal
            .borrow_mut()
            .consulted
            .push(consulted());
    }

    /// Record nothing a resolution reads from here, where `quiet`, or everything: what was asked before, handed back.
    pub fn hush(&self, quiet: bool) -> bool {
        self.shared.anchoring.quiet.replace(quiet)
    }

    /// Run `resolve` recording nothing it reads ([`Anchoring`]'s `quiet`).
    pub fn quietly<T>(&self, resolve: impl FnOnce() -> T) -> T {
        let quiet = self.shared.anchoring.quiet.replace(true);
        let resolved = resolve();
        self.shared.anchoring.quiet.set(quiet);

        resolved
    }

    // What `parent` holds under `label`, a binding where `binding` and a child module otherwise, read as an edit compares it ([`Held`]), the read recorded: the one way resolution reads a module's label.
    fn held(&self, parent: &Qualifier, label: &str, binding: bool) -> Held<'a> {
        self.consult(|| Consulted::Member {
            at: parent.with(label),
            binding,
        });

        Held::of(
            self.table.get(parent),
            self.public.get(parent),
            label,
            binding,
        )
    }

    // The target this module reaches through what `parent` holds under `label`, read through [`Context::held`].
    fn step(&self, parent: &Qualifier, label: &str, binding: bool) -> Option<Qualifier> {
        self.held(parent, label, binding)
            .seen(&self.prefix, parent, label)
    }

    // What this body's scope binds `label` to, a binding where `binding` and a module otherwise, the read recorded: the one way resolution reads its body's scope.
    fn bound(&self, label: &str, binding: bool) -> Option<Qualifier> {
        self.consult(|| Consulted::Scope {
            at: self.prefix.with(label),
            binding,
        });

        match binding {
            true => self.bindings.get(label),
            false => self.qualifiers.get(label),
        }
        .copied()
    }

    // What `module` exports, as a glob reads it, the read recorded.
    fn exports(&self, module: &Qualifier) -> Option<&'a PublicInterface> {
        self.consult(|| Consulted::Members(*module));

        self.public.get(module)
    }

    /// The `use` site of this scope that brought in the binding `label`, where one did: a binding where `binding`, and a module otherwise.
    pub fn site_of(&self, label: &str, binding: bool) -> Option<usize> {
        match binding {
            true => self.binding_sites.get(label).copied(),
            false => self.qualifier_sites.get(label).copied(),
        }
    }

    /// Every label of this scope a `use` brought in, with whether it is a binding: what a `use` site is used by.
    pub fn imported(&self) -> impl Iterator<Item = (&str, bool)> {
        self.binding_sites
            .keys()
            .map(|label| (label.as_str(), true))
            .chain(
                self.qualifier_sites
                    .keys()
                    .map(|label| (label.as_str(), false)),
            )
    }

    /// Mark the `use` site `site` used.
    pub fn use_site(&self, site: usize) {
        self.shared.sites.borrow_mut()[site].used = true;
    }

    /// The module whose body this scope is.
    pub fn prefix(&self) -> Qualifier {
        self.prefix
    }

    /// Begin lowering a source declaration: every identity it mints counts from zero, and a written type is one level across the items the declaration lowers to and no further. What a declaration's lowered form holds then depends on nothing written before it.
    pub fn begin_declaration(&self) {
        self.shared.declaring.begin();
        self.shared.anchoring.begin();
    }

    /// What the declaration begun last has asked and reported, taken: its lowering is over.
    pub fn journal(&self) -> Journal {
        std::mem::take(&mut self.shared.anchoring.journal.borrow_mut())
    }

    /// The text the declaration being lowered was sited at, read by the anchor it is a text of with its stamp, and by the text itself. `None` between declarations and within one that was built rather than written.
    pub fn sited<T>(&self, read: impl FnOnce((curios_core::Anchor, u32), &str) -> T) -> Option<T> {
        let within = self.shared.anchoring.within.borrow();
        let within = within.as_ref()?;

        Some(read(within.key(), within.text()))
    }

    /// Lower what follows as the text of the source declaration `anchored` names, which `span` covers: every span written within it becomes an extent of it, so nothing the declaration lowers to says where in its file it stands.
    pub fn anchor(&self, anchored: curios_core::Anchored, span: &Span) {
        let within = self
            .shared
            .anchoring
            .anchors
            .borrow_mut()
            .site(curios_core::Anchor::of(anchored), span);
        *self.shared.anchoring.within.borrow_mut() = Some(within);
    }

    /// The extent of `span` in the declaration being lowered: `None` outside one, and for a span that does not lie in its text.
    pub fn extent(&self, span: &Span) -> Option<curios_core::Extent> {
        self.shared.anchoring.within.borrow().as_ref()?.extent(span)
    }

    /// `term` at `span` — innermost wins if it already carries a position, per `curios_core::Term::with_extent`.
    pub fn placed(&self, span: &Span, term: curios_core::Term) -> curios_core::Term {
        match self.extent(span) {
            Some(extent) => term.with_extent(extent),
            None => term,
        }
    }

    /// What has been minted since [`Context::begin_declaration`].
    pub fn mints(&self) -> curios_core::Mints {
        curios_core::Mints {
            binders: self.shared.declaring.binders.count(),
            unbound: self.shared.declaring.unbound.borrow().clone(),
            metavariables: self.shared.declaring.metavars.count(),
            universes: self.shared.declaring.universe_seeds.borrow().clone(),
            qualities: self.shared.declaring.sorts.seeds.borrow().clone(),
            unread: self.shared.declaring.unread.borrow().clone(),
            written: self.shared.declaring.written.borrow().clone(),
            untyped: self.shared.declaring.untyped.borrow().clone(),
            hides: self.shared.declaring.hides.borrow().clone(),
            bare: self.shared.declaring.bare.borrow().clone(),
            named: self.shared.declaring.named.borrow().clone(),
            modules: self.shared.declaring.modules.borrow().clone(),
            words: self.shared.declaring.words.borrow().clone(),
            lints: self.shared.declaring.lints.borrow().clone(),
        }
    }

    /// End the declaration begun last, which lowered to the items declaring `names`: record what it minted, for every one of them.
    pub fn end_declaration(&self, names: impl IntoIterator<Item = curios_core::Global>) {
        self.shared
            .minted
            .borrow_mut()
            .declare(&Rc::new(self.mints()), names);
    }

    /// Mint a metavariable id for a surface hole, unique within its declaration.
    pub fn fresh_metavar(&self) -> usize {
        self.shared.declaring.metavars.fresh()
    }

    pub fn fresh_universe(
        &self,
        span: Option<&Span>,
        form: curios_core::SortForm,
    ) -> curios_core::Level {
        if let Some(span) = span
            && let Some(id) = self
                .shared
                .declaring
                .universe_allocations
                .borrow()
                .get(span)
        {
            assert_eq!(
                self.shared.declaring.universe_seeds.borrow()[id.0].role,
                self.universe_role(),
                "one written Type was lowered under conflicting universe roles"
            );
            return curios_core::Level::meta(*id);
        }

        let id = self.shared.declaring.universes.fresh();
        let mut seeds = self.shared.declaring.universe_seeds.borrow_mut();
        assert_eq!(id, seeds.len(), "universe seeds parallel their dense ids");
        seeds.push(curios_core::UniverseSeed {
            role: self.universe_role(),
            written: span.map(|span| curios_core::WrittenSort {
                extent: self.extent(span),
                form,
                local: self.shared.declaring.sorts.site.get() == SortSite::Local,
            }),
        });
        let id = curios_core::UniverseMetaId(id);
        if let Some(span) = span {
            self.shared
                .declaring
                .universe_allocations
                .borrow_mut()
                .insert(span.clone(), id);
        }
        curios_core::Level::meta(id)
    }

    /// The quality of the `Sort` written at `span`: one for each written `Sort`, shared by every lowering of its text, and refused where no caller states it ([`SortSite`]). A `Sort` whose text was lowered in a signature is taken wherever that text is lowered again, as a parameter's annotation is under the lambda its definition is.
    pub fn written_quality(&self, span: Option<&Span>) -> Result<curios_core::Quality, Error> {
        if let Some(span) = span
            && let Some(id) = self.shared.declaring.sorts.allocations.borrow().get(span)
        {
            return Ok(curios_core::Quality::Meta(*id));
        }
        // A `Sort` with no span is one the compiler built, in `/sys`: it stands in a signature by construction, and is lowered again, at no span to find it by, under the lambda its declaration is.
        if span.is_some()
            && let Some(site) = self.shared.declaring.sorts.site.get().refused()
        {
            return Err(Error::SortOutsideSignature { site });
        }

        let mut seeds = self.shared.declaring.sorts.seeds.borrow_mut();
        let id = curios_core::QualityMetaId(seeds.len());
        let local = self.shared.declaring.sorts.site.get() == SortSite::Local;
        seeds.push(span.map(|span| curios_core::WrittenSort {
            extent: self.extent(span),
            form: curios_core::SortForm::Sort,
            local,
        }));
        if let Some(span) = span {
            self.shared
                .declaring
                .sorts
                .allocations
                .borrow_mut()
                .insert(span.clone(), id);
        }

        Ok(curios_core::Quality::Meta(id))
    }

    /// Lower what `f` lowers with a written `Sort` standing in `site`.
    pub fn with_sorts<T>(
        &self,
        site: SortSite,
        f: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        let outer = self.shared.declaring.sorts.site.replace(site);
        let result = f();
        self.shared.declaring.sorts.site.set(outer);
        result
    }

    /// From here to the end of the declaration being lowered, a written `Sort` stands in `site`: for a declaration that is one kind of site throughout.
    pub fn sorts_stand_in(&self, site: SortSite) {
        self.shared.declaring.sorts.site.set(site);
    }

    pub fn universe_role(&self) -> curios_core::UniverseRole {
        self.shared.universe_role.get()
    }

    pub fn with_universe_role<T>(
        &self,
        role: curios_core::UniverseRole,
        f: impl FnOnce() -> Result<T, Error>,
    ) -> Result<T, Error> {
        let old = self.shared.universe_role.replace(role);
        let result = f();
        self.shared.universe_role.set(old);
        result
    }

    /// The identity a witness is lowered under: its place among the witnesses of the module that declares it.
    ///
    /// A `satisfy` declaration is anonymous by design, so it gets an identity rather than a manufactured name — see [`curios_core::Global::Witness`]. This one tells it from its module's others while the unit is lowered and no longer: the name it keeps is what its signature spells (`name_witnesses`), and a witness whose signature spells nothing keeps this one only as far as the refusal that names it.
    ///
    /// The module is this context's own prefix rather than the mount it lies within, which would be disjoint enough to be sound and too coarse to be *placed*: an import scope is keyed by `Global`, and a page asks which declarations belong to the module it renders, to which every witness in the standard library would answer `/std`.
    pub fn fresh_witness(&self) -> curios_core::WitnessId {
        let module = self.prefix;

        let mut witnesses = self.shared.witnesses.borrow_mut();
        let place = witnesses.entry(module).or_default();
        let minted = curios_core::WitnessId::Unspelled {
            module,
            place: *place,
        };
        *place += 1;

        minted
    }

    /// Mint a binder identity, rendering as `hint`.
    ///
    /// Every binder a lowered term closes over comes from here, including the continuation binders `!` desugaring introduces. `curios-elab` mints more while elaborating and starts its counter above this declaration's count ([`curios_core::Mints::binders`]), so the two sources share one identity space per declaration without colliding.
    pub fn fresh_binder(&self, hint: Option<&str>) -> curios_core::Free {
        curios_core::Free::local(self.shared.declaring.binders.fresh(), hint)
    }

    /// [`Context::fresh_binder`] for a binder written in source, at `written` among its declaration's written binders — see [`curios_core::Free::local_written`].
    pub fn fresh_written_binder(&self, hint: Option<&str>, written: u32) -> curios_core::Free {
        curios_core::Free::local_written(self.shared.declaring.binders.fresh(), hint, written)
    }

    pub fn syntax(&self) -> SyntaxRegistry {
        *self.syntax
    }

    pub fn prefixed(&self, label: &str) -> Qualifier {
        self.prefix.with(label)
    }

    /// The exact source module declarations lowered in this context belong to.
    pub fn island(&self) -> Qualifier {
        self.prefix
    }

    /// Mint the binder a name that resolved to nothing lowers to, hinted by the name as `written`, and file why it resolved to nothing beside it: what elaboration reports where it meets the binder, in the declaration that wrote the name and no other.
    pub fn unbound(&self, written: &str, failure: curios_core::Unresolved) -> curios_core::Free {
        let binder = self.fresh_binder(Some(written));
        self.shared
            .declaring
            .unbound
            .borrow_mut()
            .insert(binder, failure);
        self.shared.anchoring.journal.borrow_mut().unbound = true;
        binder
    }

    /// Whether `binder` is one a name that resolved to nothing lowered to.
    pub fn is_unbound(&self, binder: &curios_core::Free) -> bool {
        self.shared.declaring.unbound.borrow().contains_key(binder)
    }

    /// Mint the binder the bare name `label`, written as `written`, lowers to where it names nothing it is sought as, `locals` being the binders in scope where it was written, and file why beside it, as [`Context::unbound`] does. One call, because what the refusal reads of the scope for what the name could have meant is read nowhere a lowering is kept from: the declaration it unbinds is one no later lowering keeps.
    pub fn unbound_bare<'l>(
        &'l self,
        written: &str,
        label: &str,
        sought: curios_core::Sought,
        locals: impl Iterator<Item = &'l str>,
    ) -> curios_core::Free {
        let failure = self.unresolved_bare(label, sought, locals);

        self.unbound(written, failure)
    }

    // Why the bare name `label`, sought as `sought`, resolved to nothing in this module's scope: the nearest name among `locals`, the binders in scope where it was written, and the scope's own bindings, and every public binding elsewhere that carries the label ([`carriers`]).
    fn unresolved_bare<'l>(
        &'l self,
        label: &str,
        sought: curios_core::Sought,
        locals: impl Iterator<Item = &'l str>,
    ) -> curios_core::Unresolved {
        let scope = locals.chain(self.bindings.keys().map(String::as_str));

        curios_core::Unresolved {
            segment: label.to_string(),
            sought,
            within: None,
            missing: curios_core::Missing::Absent,
            nearest: nearest(label, scope).map(str::to_string),
            elsewhere: carriers(
                self.public,
                self.table,
                self.reach,
                &self.prefix,
                label,
                curios_core::Sought::Binding,
            ),
        }
    }

    // Why the head `label` of a relative path names no module of this scope: [`Context::unresolved_bare`] for the qualifiers it holds.
    fn unresolved_head(&self, label: &str) -> curios_core::Unresolved {
        curios_core::Unresolved {
            segment: label.to_string(),
            sought: curios_core::Sought::Module,
            within: None,
            missing: curios_core::Missing::Absent,
            nearest: nearest(label, self.qualifiers.keys().map(String::as_str)).map(str::to_string),
            elsewhere: carriers(
                self.public,
                self.table,
                self.reach,
                &self.prefix,
                label,
                curios_core::Sought::Module,
            ),
        }
    }

    // The refusal of the step from `parent` to `segment`, sought as `sought`, as this module may take it: `leaf` where the step is the last segment of the name it was written in.
    fn unresolved_step(
        &self,
        parent: &Qualifier,
        segment: &str,
        sought: curios_core::Sought,
        leaf: bool,
    ) -> Error {
        Error::unresolved(
            unresolved(
                self.public,
                self.table,
                self.reach.mounts(),
                &self.prefix,
                parent,
                segment,
                sought,
            ),
            leaf,
        )
    }

    /// Bring the module `name` into this scope as `qualifier`, claimed at `at` where the claim was written. A label claimed twice is refused with where it was claimed first.
    pub fn insert_scope(
        &mut self,
        qualifier: String,
        at: Option<&Span>,
        name: Qualifier,
    ) -> Result<(), Error> {
        if self.qualifiers.contains_key(&qualifier) {
            let first = self.qualifier_claims.get(&qualifier).cloned();

            return Err(Error::QualifierConflict { qualifier, first });
        }

        if let Some(at) = at {
            self.qualifier_claims.insert(qualifier.clone(), at.clone());
        }
        self.qualifiers.insert(qualifier, name);
        Ok(())
    }

    /// Bring the binding `name` into this scope as `label`, as [`Context::insert_scope`] brings a module.
    pub fn insert_binding(
        &mut self,
        label: String,
        at: Option<&Span>,
        name: Qualifier,
    ) -> Result<(), Error> {
        if self.bindings.contains_key(&label) {
            let first = self.binding_claims.get(&label).cloned();

            return Err(Error::BindingConflict { label, first });
        }

        if let Some(at) = at {
            self.binding_claims.insert(label.clone(), at.clone());
        }
        self.bindings.insert(label, name);
        Ok(())
    }

    // Where the `use` being resolved wrote the selector or the glob it is resolving.
    fn site_span(&self) -> Option<Span> {
        self.shared.sites.borrow()[self.current_site?].span.clone()
    }

    // Walk from `start` through `segments` as child modules visible to this module, following each entry's re-export target: the module each segment reaches, in order. A step that fails is refused where it stopped ([`unresolved`]).
    fn walk_children(
        &self,
        start: Qualifier,
        segments: &[String],
    ) -> Result<Vec<Qualifier>, Error> {
        let mut current = start;
        let mut reached = Vec::with_capacity(segments.len());

        for segment in segments {
            match self.step(&current, segment, false) {
                Some(target) => {
                    current = target;
                    reached.push(target);
                }
                None => {
                    return Err(self.unresolved_step(
                        &current,
                        segment,
                        curios_core::Sought::Module,
                        false,
                    ));
                }
            }
        }

        Ok(reached)
    }

    // Resolve the module each of `name`'s first `upto` segments reaches, in order: from the module root (absolute) or the lexically-bound head qualifier (relative — the head is consumed as the start, so the walk runs over `segments[1..upto]`).
    //
    // **What is guarded is the reach the author spelled, not where the name they wrote happens to live.** An absolute path names its root outright, and a relative one whose head is a module of this scope reaches the same place by another spelling — both are guarded at the head, so `sys/Nat/add` is refused exactly as `/sys/Nat/add` is. A head an *import* put in scope is not: that `use` was vetted where it was written, against the facade the standard library offers, and a type re-exported out of an internal root carries its constructors with it. Walking into them is reaching through the facade rather than past it, so `True/qed` under `use /std/{True}` is the consumer's to write even though the declaration sits in `/sys`.
    fn resolve_module_steps(&self, name: &Name, upto: usize) -> Result<Vec<Qualifier>, Error> {
        let segments = name.qualifier().segments();

        let resolved = if name.is_abs() {
            // The root the path names is its head; a re-export the walk passes through past it is the facade's to give.
            let first = upto.min(1);
            let mut reached = self.walk_children(Qualifier::empty(), &segments[..first])?;
            let root = reached.last().copied().unwrap_or_else(Qualifier::empty);
            self.guarded(&root, name, first)?;
            reached.extend(self.walk_children(root, &segments[first..upto])?);
            reached
        } else {
            let head = name.head();
            let start = self
                .bound(head, false)
                .ok_or_else(|| Error::unresolved(self.unresolved_head(head), false))?;
            self.note_qualifier_use(head);

            // An imported label carries the site its `use` came through; a declaration and an ambient sibling module carry none, and those are the heads a guard still answers for.
            if !self.qualifier_sites.contains_key(head) {
                self.guarded(&start, name, 1)?;
            }

            let mut reached = vec![start];
            reached.extend(self.walk_children(start, &segments[1..upto])?);
            reached
        };

        Ok(resolved)
    }

    // Refuse a reach into a root this unit may not name, `module` being what `name` resolved to up to its segment `after`: the refusal of a name that does not resolve, for the reason the reach gives ([`out_of_reach`]).
    fn guarded(&self, module: &Qualifier, name: &Name, after: usize) -> Result<(), Error> {
        let Some(missing) = self.reach.refused(module.segments()) else {
            return Ok(());
        };

        // What was reached for under the root: the module the path stepped to next, or, where the root is all that resolved, the segment written after it — a module where more follow, and either a module or a binding where it is the name's last.
        let written = name.qualifier().segments();
        let wanted = match module.segments().get(1) {
            Some(next) => Some((next.as_str(), curios_core::Sought::Module)),
            None => written.get(after).map(|next| {
                let sought = match after + 1 == written.len() {
                    true => curios_core::Sought::Either,
                    false => curios_core::Sought::Module,
                };

                (next.as_str(), sought)
            }),
        };

        Err(Error::unresolved(
            out_of_reach(
                self.public,
                self.table,
                self.reach,
                &self.prefix,
                module.segments(),
                missing,
                wanted,
            ),
            false,
        ))
    }

    // The module each segment of `name` before its last reaches, in order, and that last segment.
    fn resolve_parent_steps(&self, name: &Name) -> Result<(Vec<Qualifier>, String), Error> {
        let last = name.qualifier().segments().len() - 1;
        let reached = self.resolve_module_steps(name, last)?;

        Ok((reached, name.last().to_string()))
    }

    // Import the module child `label` out of `parent`, registering it as a qualifier in the current lexical scope.
    fn import_module_label(&mut self, parent: &Qualifier, label: &str) -> Result<Qualifier, Error> {
        match self.step(parent, label, false) {
            Some(target) => {
                self.insert_scope(label.to_string(), self.site_span().as_ref(), target)?;
                if let Some(site) = self.current_site {
                    self.qualifier_sites.insert(label.to_string(), site);
                }
                self.record_module_import(&target, label);
                Ok(target)
            }
            None => Err(self.unresolved_step(parent, label, curios_core::Sought::Module, true)),
        }
    }

    // Import the binding `label` out of `parent`, registering it in the current lexical scope.
    fn import_binding_label(
        &mut self,
        parent: &Qualifier,
        label: &str,
    ) -> Result<Qualifier, Error> {
        match self.step(parent, label, true) {
            Some(target) => {
                self.insert_binding(label.to_string(), self.site_span().as_ref(), target)?;
                if let Some(site) = self.current_site {
                    self.binding_sites.insert(label.to_string(), site);
                }
                self.record_import(&target, label.to_string());
                Ok(target)
            }
            None => Err(self.unresolved_step(parent, label, curios_core::Sought::Binding, true)),
        }
    }

    // Import both the module and binding slots of `label` — used by glob and the `Both` group item. Either or both may be absent.
    fn import_dual_label(&mut self, parent: &Qualifier, label: &str) -> Result<UseResolved, Error> {
        let module = self.step(parent, label, false);
        let binding = self.step(parent, label, true);

        let mut result = UseResolved {
            module: None,
            binding: None,
        };

        if let Some(target) = module {
            self.insert_scope(label.to_string(), self.site_span().as_ref(), target)?;
            if let Some(site) = self.current_site {
                self.qualifier_sites.insert(label.to_string(), site);
            }
            self.record_module_import(&target, label);
            result.module = Some(target);
        }

        if let Some(target) = binding {
            self.insert_binding(label.to_string(), self.site_span().as_ref(), target)?;
            if let Some(site) = self.current_site {
                self.binding_sites.insert(label.to_string(), site);
            }
            self.record_import(&target, label.to_string());
            result.binding = Some(target);
        }

        Ok(result)
    }

    // Record that the binding `target` is in scope of this body under `spelling`, from here on, as it was written: which of two spellings of one binding a reader is shown is decided where one is spelled (`spell`).
    fn record_import(&mut self, target: &Qualifier, spelling: String) {
        self.record(curios_core::Import::Binding {
            global: curios_core::Global::Authored(*target),
            spelling,
        });
    }

    // Record that the module imported under `label` is in scope of this body, from here on: its public bindings are, each spelled through the label — `Eq/cong` for `use /std/{Eq}` — and which they are is the module's interface to say, read where the unit is assembled (`module_members`), never here. Its direct bindings are listed for what a goal may be offered; a member further down is spelled through the same label, from the paths the units give it (`spell`), so nothing is recorded of it here.
    fn record_module_import(&mut self, module: &Qualifier, label: &str) {
        self.record(curios_core::Import::Module {
            module: *module,
            label: label.to_string(),
        });
    }

    fn record(&mut self, import: curios_core::Import) {
        self.in_scope.push(import);
    }

    /// Record what this body's `use` declarations brought into scope, once every item of it is lowered.
    pub fn close_body(&self) {
        self.shared
            .imports
            .borrow_mut()
            .hold(self.prefix, self.in_scope.clone());
        self.shared
            .imports
            .borrow_mut()
            .hold_lines(self.prefix, self.lines.clone());
        self.shared.closed.borrow_mut().insert(self.prefix);
    }

    // Snapshot the imports in scope of this body as the view of the declaration `owner` — what a goal inside it may be offered, and what a page resolves the names in its signature through. `None` is the entrypoint tail, which closes the root body.
    //
    // Keyed by `Global` rather than by `Qualifier`, because a `satisfy` is anonymous: its identity is a `Global::Witness` and there is no name to hand over. Every other declaration wraps its own qualifier at the call site.
    pub fn record_import_scope(&self, owner: Option<&curios_core::Global>) {
        let mut imports = self.shared.imports.borrow_mut();
        let in_scope = curios_core::InScope {
            body: self.prefix,
            count: u32::try_from(self.in_scope.len())
                .expect("a body's imports are counted in a u32"),
        };
        match owner {
            Some(owner) => {
                imports.scope(*owner, in_scope);
                self.shared
                    .anchoring
                    .journal
                    .borrow_mut()
                    .scoped
                    .push(*owner);
            }
            None => imports.scope_tail(in_scope),
        }
    }

    pub fn resolve_module_use(&mut self, name: &Name) -> Result<Qualifier, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let (reached, label) = self.resolve_parent_steps(name)?;
            let parent = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let target = self.import_module_label(&parent, &label)?;
            self.note_written(name);
            Ok((reached, target))
        })();
        let (reached, target) = result.map_err(|e| attach(e, name))?;
        let selected = self.line_named(target);
        self.note_line(name, &reached, &[selected], from);

        Ok(target)
    }

    pub fn resolve_binding_use(&mut self, name: &Name) -> Result<Qualifier, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let (reached, label) = self.resolve_parent_steps(name)?;
            let parent = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let target = self.import_binding_label(&parent, &label)?;
            self.note_written(name);
            Ok((reached, target))
        })();
        let (reached, target) = result.map_err(|e| attach(e, name))?;
        self.note_line(
            name,
            &reached,
            &[curios_core::LineNamed::Declaration(
                curios_core::Global::Authored(target),
            )],
            from,
        );

        Ok(target)
    }

    pub fn resolve_both_use(&mut self, name: &Name) -> Result<UseResolved, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let (reached, label) = self.resolve_parent_steps(name)?;
            let parent = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let has_module = self.step(&parent, &label, false).is_some();
            let has_binding = self.step(&parent, &label, true).is_some();

            if !has_module && !has_binding {
                return Err(self.unresolved_step(
                    &parent,
                    &label,
                    curios_core::Sought::Either,
                    true,
                ));
            }

            let resolved = self.import_dual_label(&parent, &label)?;
            self.note_written(name);
            Ok((reached, resolved))
        })();
        let (reached, resolved) = result.map_err(|e| attach(e, name))?;
        let declaration = resolved.binding.map(|binding| {
            curios_core::LineNamed::Declaration(curios_core::Global::Authored(binding))
        });
        let module = resolved.module.map(|module| self.line_named(module));
        let selected = declaration.into_iter().chain(module).collect::<Vec<_>>();
        self.note_line(name, &reached, &selected, from);

        Ok(resolved)
    }

    // A glob `use a/b/*` names a module directly and imports every public child and binding it exposes (including its re-exports), each under its own label.
    pub fn resolve_glob(&mut self, name: &Name) -> Result<Vec<(String, UseResolved)>, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let reached = self.resolve_module_steps(name, name.qualifier().segments().len())?;
            let module = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let interface = self.exports(&module).ok_or_else(|| Error::ModuleNotFound {
                path: module.join(),
            })?;

            let mut labels = interface
                .children
                .keys()
                .chain(interface.bindings.keys())
                .cloned()
                .collect::<Vec<_>>();
            labels.sort();
            labels.dedup();

            let imported = labels
                .into_iter()
                .map(|label| {
                    let resolved = self.import_dual_label(&module, &label)?;
                    Ok((label, resolved))
                })
                .collect::<Result<Vec<_>, Error>>()?;
            // A glob that brings nothing in refers to nothing, so it reaches no mount.
            if !imported.is_empty() {
                self.note_written(name);
            }
            Ok((reached, imported))
        })();
        let (reached, imported) = result.map_err(|e| attach(e, name))?;
        self.note_line(name, &reached, &[], from);

        Ok(imported)
    }

    // What a line names where it names the module `module`: the family or the concept whose namespace it is, or the module.
    fn line_named(&self, module: Qualifier) -> curios_core::LineNamed {
        match self.reached_kind(module) {
            Reached::Namespace(namespace) => {
                curios_core::LineNamed::Declaration(curios_core::Global::Authored(namespace))
            }
            Reached::Module(module) => curios_core::LineNamed::Module(module),
        }
    }

    // Record what the `use` line being resolved writes of the path `name`, `reached` being the module each segment before the last reaches: each such segment, and the last naming each of `selected`, where the line writes it, the last stating the body's imports the line made from `from` on ([`curios_core::LineRole::Brings`]). A glob selects nothing: its path names the module it brings the members of, and its last segment states them.
    fn note_line(
        &mut self,
        name: &Name,
        reached: &[Qualifier],
        selected: &[curios_core::LineNamed],
        from: usize,
    ) {
        let line = self
            .current_site
            .and_then(|site| self.shared.sites.borrow()[site].line.clone());
        let Some(line) = line else {
            return;
        };
        let count =
            |imports: usize| u32::try_from(imports).expect("a body's imports are counted in a u32");
        let brings = curios_core::LineRole::Brings {
            from: count(from),
            to: count(self.in_scope.len()),
        };
        let spans = name.segment_spans();
        let mut written = spans
            .iter()
            .zip(reached)
            .map(|(span, module)| {
                (
                    span.clone(),
                    self.line_named(*module),
                    curios_core::LineRole::Reaches,
                )
            })
            .collect::<Vec<_>>();
        match spans.get(reached.len()) {
            Some(last) => {
                written.extend(selected.iter().map(|names| (last.clone(), *names, brings)));
            }
            None => {
                if let Some((_, _, role)) = written.last_mut() {
                    *role = brings;
                }
            }
        }
        for (span, names, role) in written {
            if let Some(at) =
                span.and_then(|span| self.shared.anchoring.line(self.prefix, &line, &span))
            {
                self.lines.push(curios_core::LineName { at, names, role });
            }
        }
    }

    /// Record that this body's `mod` line written `label` declares the module of that name, where the line writes it.
    pub fn note_mod_line(&mut self, label: &Label) {
        let module = self.prefixed(label);
        let Some(at) = label
            .span()
            .and_then(|span| self.shared.anchoring.line(self.prefix, span, span))
        else {
            return;
        };
        self.lines.push(curios_core::LineName {
            at,
            names: curios_core::LineNamed::Module(module),
            role: curios_core::LineRole::Declares,
        });
    }

    // Record what each segment `name` writes before its last reaches, `reached` being the module each reaches: a module a `mod` line declares, or the declaration whose namespace it is — a family's, which holds its constructors, or a concept's, which holds its methods. What the segment reaches is read as resolution reads a member, the read recorded, so a namespace that changes kind lowers the declaration again.
    fn note_segments(&self, name: &Name, reached: &[Qualifier]) {
        let mut prefix = Qualifier::empty();
        for ((segment, span), module) in name
            .qualifier()
            .segments()
            .iter()
            .zip(name.segment_spans())
            .zip(reached)
        {
            prefix = prefix.with(segment);
            let kind = self.reached_kind(*module);
            // What the walk reached is an answer of the declaration's, asked again before a later lowering keeps it.
            self.shared.anchoring.journal.borrow_mut().walked.record(
                Lookup {
                    absolute: name.is_abs(),
                    path: prefix,
                },
                kind,
            );
            let Some(at) = span.as_ref().and_then(|span| self.extent(span)) else {
                continue;
            };
            match kind {
                Reached::Namespace(module) => {
                    self.named(at, curios_core::Global::Authored(module));
                }
                Reached::Module(module) => {
                    self.shared
                        .declaring
                        .modules
                        .borrow_mut()
                        .push((at, module));
                }
            }
        }
    }

    // What `module`, which a walk reached, is: a declaration's namespace — a family's or a concept's — or a module a `mod` line declares, read as resolution reads a member.
    fn reached_kind(&self, module: Qualifier) -> Reached {
        let declared = match module.is_root() {
            true => None,
            false => {
                self.held(&module.without_last(), module.last(), false)
                    .declared
            }
        };

        match declared {
            Some(Declares::Child(
                ChildInfo::InductConstructors { .. } | ChildInfo::ConceptMethods { .. },
            )) => Reached::Namespace(module),
            _ => Reached::Module(module),
        }
    }

    /// Whether the walk of the path `lookup` reaches `reached` where this context stands, as [`Context::answers`] asks a name again.
    pub fn reaches(&self, lookup: &Lookup, reached: &Reached) -> bool {
        let name = Name::new(lookup.absolute, lookup.path);
        let walked = self.quietly(|| {
            let steps = self
                .resolve_module_steps(&name, name.qualifier().segments().len())
                .ok()?;

            Some(self.reached_kind(*steps.last()?))
        });

        walked.as_ref() == Some(reached)
    }

    // What the lowering reads of a name resolved to `target`: a concept's method where `target` is a binding of the namespace a concept declares ([`concept_method`]), and the declaration it is otherwise. Read off what the module holding the namespace holds under its label, through the reading every step takes, so an edit making the namespace another kind's reaches the declaration, and asking it again compares the answer.
    fn found(&self, target: Qualifier) -> Found {
        // A name of the root's own stands in no namespace.
        if target.is_single() {
            return Found::Declaration(target);
        }
        let namespace = target.without_last();
        let held = self.held(&namespace.without_last(), namespace.last(), false);

        match held.declared.is_some_and(Declares::is_concept_methods) {
            true => Found::Method(target),
            false => Found::Declaration(target),
        }
    }

    // Resolve a qualified/absolute term reference to its canonical binding target, reading the frozen public interfaces, and answer what the lowering reads of it.
    pub fn resolve_term_name(&self, name: &Name) -> Result<Found, Error> {
        let result = (|| {
            let last = name.qualifier().segments().len() - 1;
            let reached = self.resolve_module_steps(name, last)?;
            let parent = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let label = name.last();
            match self.step(&parent, label, true) {
                Some(target) => {
                    self.note_written(name);
                    self.note_segments(name, &reached);
                    let found = self.found(target);
                    self.asked(name, found);
                    Ok(found)
                }
                None => {
                    Err(self.unresolved_step(&parent, label, curios_core::Sought::Binding, true))
                }
            }
        })();
        result.map_err(|e| attach(e, name))
    }

    /// What the module's scope binds under the bare name `name` where a binder of the declaration hides it ([`Context::resolve_bare`]'s read, recorded as that one is): what the binder hides, which no use of the name reaches, so no `use` is used by it. A name a module gains under it then lowers the declaration again.
    pub fn hidden(&self, name: &Name) -> Option<Found> {
        let target = self.bound(name.head(), true)?;
        let found = self.found(target);
        self.asked(name, found);

        Some(found)
    }

    /// What the bare name `name` is bound to in this module's scope, where it is — a declaration of the module or a label a `use` brought in, whose `use` is then used — as the lowering reads it ([`Found`]). A binder of the declaration itself is the lowerer's to find first.
    pub fn resolve_bare(&self, name: &Name) -> Option<Found> {
        let target = self.bound(name.head(), true)?;
        self.note_binding_use(name.head());
        self.note_bare(name);
        let found = self.found(target);
        self.asked(name, found);

        Some(found)
    }

    /// Record that the declaration being lowered resolved `name`, as written, and was answered `found`.
    fn asked(&self, name: &Name, found: Found) {
        let lookup = Lookup {
            absolute: name.is_abs(),
            path: *name.qualifier(),
        };
        self.shared
            .anchoring
            .journal
            .borrow_mut()
            .trace
            .record(lookup, found);
    }

    /// Whether `lookup` is answered `found` where this context stands, asked through the door the lowerer asked it through: a bare name of this module's scope, any other of the modules it may see. A resolution the scope now refuses answers no, and so does one reaching the same path where it is now a method and was not, or the reverse.
    pub fn answers(&self, lookup: &Lookup, found: &Found) -> bool {
        let name = Name::new(lookup.absolute, lookup.path);
        let answer = self.quietly(|| match name.is_abs() || !name.is_single() {
            true => self.resolve_term_name(&name).ok(),
            false => self.resolve_bare(&name),
        });

        answer.as_ref() == Some(found)
    }

    /// Drop what has been asked since the declaration began: the questions of a trace asked again are no questions of the declaration.
    pub fn forget_asked(&self) {
        let mut journal = self.shared.anchoring.journal.borrow_mut();
        journal.trace = curios_core::Trace::default();
        journal.walked = curios_core::Trace::default();
    }
}

// The refusal of a resolution, located at the half of the written name it is about: a `use m/{a}` member carries the group's span for its path and the selector's own for its last segment, and only the error says which is wrong. Every other name was written as one run of text, where the two are the same span.
fn attach(error: Error, name: &Name) -> Error {
    let span = match error.names_the_leaf() {
        true => name.leaf_span(),
        false => name.span(),
    };

    match span {
        Some(span) => error.at(span.clone()),
        None => error,
    }
}

// The refusal of a name a module already declares, located at the declaration that arrived second — which is why the inserters take the written [`Label`] rather than a copy of its text.
fn duplicate(label: &Label) -> Error {
    located(
        Error::DuplicateDeclaration {
            label: label.to_string(),
        },
        label,
    )
}

// [`duplicate`] for a label a structure already declares as a *field*. A field is not a module declaration — it occupies a slot in the structure's telescope and never reaches an inserter — so it needs its own refusal, and the message says so.
pub fn duplicate_field(label: &Label) -> Error {
    located(
        Error::DuplicateField {
            label: label.to_string(),
        },
        label,
    )
}

// A refusal placed at the word it is about. A label the compiler spelled rather than parsed carries no span and reports unlocated, which is right for the one caller that has none: a mount claims a prefix on no source line.
fn located(error: Error, label: &Label) -> Error {
    match label.span() {
        Some(span) => error.at(span.clone()),
        None => error,
    }
}
