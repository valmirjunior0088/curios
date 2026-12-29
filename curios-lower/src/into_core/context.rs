use {
    super::{
        Consulted, Found, Held, Lookup, PublicInterface, Reach, Reached, Scoped, Shared, carriers,
        lost, out_of_reach, unresolved, visible_binding, visible_child,
    },
    crate::{Error, OrderedMap},
    curios_common::{Entropy, Mount, Qualifier, Span, nearest},
    curios_core::Shaped,
    curios_surface::{
        Anchors, Hiding, HoleKey, Import, InScope, Label, LineName, LineNamed, LineRole, Lint,
        Lowered, LoweredSort, Minted, Mints, ModuleError, Name, SortKey, SortPlace, SyntaxRegistry,
        Within,
    },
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
    anchors: RefCell<Anchors>,
    /// `None` between declarations, and within one that was built rather than written: a term lowered then holds no position.
    within: RefCell<Option<Within>>,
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
    /// The signature of a `def`, an `induct` or a `struct`, which each use reads and states the sort of.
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

/// The sorts the declaration being lowered has written, and whether a `Sort` may be written where its lowering stands.
#[derive(Default)]
pub struct WrittenSorts {
    /// The key of the next sort, from zero for each declaration.
    keys: Entropy<usize>,
    /// Each written sort by its span: one written `Type`, `Prop` or `Sort` is one sort however many times its text is lowered.
    allocations: RefCell<HashMap<Span, LoweredSort>>,
    site: Cell<SortSite>,
}

impl WrittenSorts {
    /// Begin a declaration with nothing written, every field named as [`Declaring::begin`] names its own.
    fn begin(&self) {
        let Self {
            keys,
            allocations,
            site,
        } = self;

        keys.reset();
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
    /// Every bare name a binder of the declaration hides, with what the module's scope binds under it, where it binds anything ([`Context::hidden`]).
    pub hidden: curios_core::Trace<Lookup, Option<Found>>,
    /// Every binding resolving those names read, as each was read — see [`Consulted`]. What a `use` declaration's resolution read too, where it is the one being resolved.
    pub consulted: Vec<Consulted>,
    /// The names it recorded an import scope for.
    pub scoped: Vec<curios_core::Global>,
    /// Whether a name it wrote resolved to nothing. Elaboration refuses such a declaration, and no later lowering keeps what it lowered to.
    pub unbound: bool,
}

impl Anchoring {
    /// Where each declaration this lowering reached lies.
    pub fn into_anchors(self) -> Anchors {
        self.anchors.into_inner()
    }

    /// The span `extent` lies on, among the declarations this lowering has reached.
    pub fn resolved(&self, extent: &curios_core::Extent) -> Option<Span> {
        self.anchors.borrow().resolve(extent)
    }

    /// Where `name` was written, among the declarations this lowering has reached.
    pub fn label(&self, name: &curios_core::Global) -> Option<Span> {
        Anchors::label(&[&self.anchors.borrow()], name)
    }

    /// Record that `name` was written at `label`: where a report about it is placed when nothing in it is.
    pub fn name(&self, name: curios_core::Global, label: curios_core::Extent) {
        self.anchors.borrow_mut().name(name, label);
    }

    /// Record that the structure `structure` wrote its labelled fields at `fields` ([`curios_surface::Anchors::name_fields`]).
    pub fn name_fields(
        &self,
        structure: curios_core::Global,
        fields: Vec<(String, curios_core::Extent)>,
    ) {
        self.anchors.borrow_mut().name_fields(structure, fields);
    }

    /// Forget where `name` was written ([`curios_surface::Anchors::unname`]).
    pub fn unname(&self, name: &curios_core::Global) {
        self.anchors.borrow_mut().unname(name);
    }

    /// The extent of `at` in `line`, a line of `module` that declares no item — a `use` declaration, or the name a `mod` line gives — sited as a text of the module's namespace for the report that stands on it.
    pub fn line(&self, module: Qualifier, line: &Span, at: &Span) -> Option<curios_core::Extent> {
        let anchor = curios_core::Anchor::of(curios_core::Anchored::Namespace(module));

        self.anchors.borrow_mut().site(anchor, line).extent(at)
    }

    /// What the selection at `at`, in a `use` line of a module's namespace, is told at and as: a selector at its own word, and a glob over its whole line, as its path, since the glob itself is one character.
    pub fn selection(&self, at: &curios_core::Extent) -> (curios_core::Extent, String) {
        let anchors = self.anchors.borrow();
        let line = anchors
            .text(at.anchor, at.stamp)
            .expect("a line a selection stands in is held");
        // A `use` line ends at its group, so a glob's path is the line's last word.
        if let Some(path) = line
            .split_whitespace()
            .next_back()
            .filter(|word| word.ends_with("/*"))
        {
            let whole = curios_core::Extent {
                start: 0,
                end: u32::try_from(line.len()).expect("a text is measured in a u32"),
                ..*at
            };

            return (whole, path.to_string());
        }

        (*at, line[at.start as usize..at.end as usize].to_string())
    }

    /// Forget every namespace text nothing stands in, `placed` being where each lint and each name a line writes stands: one sited for a lint this lowering no longer finds, or kept from a baseline whose line is gone.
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
pub struct FlatDef {
    pub name: curios_core::Global,
    pub kind: curios_core::DefinitionKind,
    /// Where the definition's name was written: what the `unused-declaration` lint underlines, and where a report about the definition is placed when it holds no position of its own. A test's is its name, and a witness's the concept application its `satisfy` states. `None` for one that was built rather than written, a `foreign` row the prelude synthesized among them, and for one a later lowering keeps, whose place was taken where it was lowered.
    pub span: Option<Span>,
    pub island: Qualifier,
    pub type_: Lowered,
    pub body: Lowered,
}

impl FlatDef {
    pub fn into_core(self) -> curios_core::Definition<Lowered> {
        curios_core::Definition {
            name: self.name,
            kind: self.kind,
            universe_context: curios_core::UniverseContext::empty(),
            // Neither is lowering's to know: elaboration states both as the item is published.
            proof: false,
            value_sort: None,
            type_: self.type_,
            body: self.body,
        }
    }

    /// Whether this definition's type or body names the definition itself — what makes a lone `def` the recursive group of one the certifier needs it to be.
    pub fn mentions_itself(&self) -> bool {
        self.type_.mentions_declaration(&self.name) || self.body.mentions_declaration(&self.name)
    }
}

/// One name a nominal declaration declares a former under, as the lowering holds it: its entry, and where it and the names it declares beside its former were written.
#[derive(Clone)]
pub struct FlatNominal {
    pub name: curios_core::Global,
    pub entry: curios_core::Nominal<Lowered>,
    /// Where the declaration's name was written: what the `unused-declaration` lint underlines. `None` for one a later lowering keeps, whose place was taken where it was lowered.
    pub span: Option<Span>,
    /// The names it declares beside its former, each with where it was written: a concept's methods and a family's constructors. Empty for one a later lowering keeps.
    pub members: Vec<(curios_core::Global, Option<Span>)>,
    /// A structure's labelled fields, each with where it was written. Empty for anything else, and for one a later lowering keeps.
    pub fields: Vec<(String, Option<Span>)>,
}

impl FlatNominal {
    /// Its former, as its entry makes it ([`curios_core::Made::former`]).
    pub fn former(&self) -> curios_core::Made<Lowered> {
        curios_core::Made::former(self.name, &self.entry)
    }
}

/// A `foreign` declaration as the lowering holds it, and where its name was written: what the `unused-declaration` lint underlines. `None` for one a later lowering keeps, whose place was taken where it was lowered.
#[derive(Clone)]
pub struct FlatForeign {
    pub foreign: curios_core::Foreign<Lowered>,
    pub span: Option<Span>,
}

#[derive(Clone)]
pub enum FlatItem {
    Def(FlatDef),
    Rec(Vec<FlatDef>),
    /// A recursive group taken from a baseline as it was closed: no member's terms are opened again, and what the unit-wide passes read of it was taken where it was lowered.
    Kept(curios_core::RecItem<Lowered>),
    /// A nominal declaration: each name of one `induct`, `struct` or `concept` item with its entry, in declaration order.
    Nominal(Vec<FlatNominal>),
    Foreign(Box<FlatForeign>),
}

impl FlatItem {
    /// Every name the item declares, as its Core item will ([`curios_core::Item::declared_names`]): each definition's, `foreign`'s or former's, then each family's constructors, which its entry names.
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
            .map(|(name, _)| name)
            .chain(constructors)
            .collect()
    }

    /// The names of a nominal declaration with their entries: none for an item of definitions.
    pub fn nominals(&self) -> &[FlatNominal] {
        match self {
            FlatItem::Nominal(nominals) => nominals,
            FlatItem::Def(_) | FlatItem::Rec(_) | FlatItem::Kept(_) | FlatItem::Foreign(_) => &[],
        }
    }

    /// The `foreign` the item is, where it is one.
    pub fn foreign(&self) -> Option<&FlatForeign> {
        match self {
            FlatItem::Foreign(foreign) => Some(foreign),
            FlatItem::Def(_) | FlatItem::Rec(_) | FlatItem::Kept(_) | FlatItem::Nominal(_) => None,
        }
    }

    /// Where each name [`FlatItem::declared`] lists of a definition, a `foreign` or a former the walk lowered was written: none of a group kept closed.
    pub fn spans(&self) -> Vec<Option<&Span>> {
        self.defs()
            .iter()
            .map(|def| def.span.as_ref())
            .chain(self.foreign().map(|foreign| foreign.span.as_ref()))
            .chain(self.nominals().iter().map(|nominal| nominal.span.as_ref()))
            .collect()
    }

    /// The item's definitions as the walk lowered them: one for a `def`, every one of a group, and none of a group kept closed, of a nominal declaration or of a `foreign`.
    pub fn defs(&self) -> &[FlatDef] {
        match self {
            FlatItem::Def(def) => std::slice::from_ref(def),
            FlatItem::Rec(defs) => defs.as_slice(),
            FlatItem::Kept(_) | FlatItem::Nominal(_) | FlatItem::Foreign(_) => &[],
        }
    }

    /// [`FlatItem::defs`], to rename a member.
    pub fn defs_mut(&mut self) -> &mut [FlatDef] {
        match self {
            FlatItem::Def(def) => std::slice::from_mut(def),
            FlatItem::Rec(defs) => defs.as_mut_slice(),
            FlatItem::Kept(_) | FlatItem::Nominal(_) | FlatItem::Foreign(_) => &mut [],
        }
    }

    /// Each definition of the item, the `foreign` it is, or each name its declaration declares a former under: its name and what it is declared as.
    pub fn declared(&self) -> impl Iterator<Item = (curios_core::Global, curios_core::Declared)> {
        let kept = match self {
            FlatItem::Kept(rec) => Some(rec),
            FlatItem::Def(_) | FlatItem::Rec(_) | FlatItem::Nominal(_) | FlatItem::Foreign(_) => {
                None
            }
        };
        let kept = kept.into_iter().flat_map(|rec| {
            rec.definitions()
                .into_iter()
                .map(|definition| (definition.name, definition.kind.declared(&definition.type_)))
        });

        self.defs()
            .iter()
            .map(|def| (def.name, def.kind.declared(&def.type_)))
            .chain(kept)
            .chain(
                self.foreign()
                    .map(|held| (held.foreign.name, curios_core::Declared::Foreign)),
            )
            .chain(
                self.nominals()
                    .iter()
                    .map(|nominal| (nominal.name, nominal.entry.declared())),
            )
    }

    /// Every declaration this item's types and bodies name: the edges `unused-declaration` walks, with what its registry entries name beside them (`node_reference_names`). Locals are dropped: an item's binders are its own business, and reachability is a question about definitions.
    pub fn declarations_named(&self) -> HashSet<curios_core::Global> {
        let formers = self
            .nominals()
            .iter()
            .map(FlatNominal::former)
            .collect::<Vec<_>>();

        self.defs()
            .iter()
            .map(|def| (&def.type_, &def.body))
            .chain(formers.iter().map(|former| (&former.type_, &former.body)))
            .flat_map(|(type_, body)| type_.reaches().into_iter().chain(body.reaches()))
            .chain(
                self.foreign()
                    .into_iter()
                    .flat_map(|held| held.foreign.reaches()),
            )
            .collect()
    }

    /// The item, a group closed over locals its declaration's lowering never minted, as `minted` records it.
    pub fn into_core(self, minted: &Minted) -> curios_core::Item<Lowered> {
        match self {
            FlatItem::Def(def) => curios_core::Item::Def(Box::new(def.into_core())),
            FlatItem::Kept(rec) => curios_core::Item::Rec(rec),
            FlatItem::Foreign(held) => curios_core::Item::Foreign(Box::new(held.foreign)),
            FlatItem::Nominal(nominals) => curios_core::Item::Nominal(curios_core::Nominals::new(
                nominals
                    .into_iter()
                    .map(|nominal| (nominal.name, nominal.entry))
                    .collect(),
            )),
            FlatItem::Rec(items) => {
                let floor = items
                    .iter()
                    .map(|def| minted.of(&def.name).binders)
                    .max()
                    .unwrap_or(0);

                curios_core::Item::Rec(group(items, floor))
            }
        }
    }
}

/// The group `items` are. Each member's written name stays as written in its siblings' terms and its own, its place kept for whatever reads the lowered text; elaboration, which knows the group, binds it. So the group's binder is named by nothing yet, and closes over locals counted from `floor`, what the declaration's lowering minted: a name that resolved to nothing lowers to a local below it, which the group would otherwise take for one of its members.
fn group(items: Vec<FlatDef>, floor: u64) -> curios_core::RecItem<Lowered> {
    curios_core::RecItem::new(
        items
            .into_iter()
            .zip(floor..)
            .map(|(def, index)| {
                let hint = def.name.qualifier().map(Qualifier::last);
                (curios_core::Free::local(index, hint), def.into_core())
            })
            .collect(),
    )
}

/// How a module declares one child: what makes the namespace the child is, and whether it is written `pub`.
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
    /// The namespace of a family or a concept the parser could not read, whose members nothing says: public, as the name of a broken item is, so that a step into it from anywhere is withheld.
    Broken,
}

impl ChildInfo {
    fn is_public(self) -> bool {
        match self {
            ChildInfo::Ordinary { vis_pub } | ChildInfo::ConceptMethods { vis_pub } => vis_pub,
            ChildInfo::InductConstructors { vis_pub, rep_pub } => vis_pub && rep_pub,
            ChildInfo::Broken => true,
        }
    }

    fn is_opaque_constructor_namespace(self) -> bool {
        matches!(self, ChildInfo::InductConstructors { rep_pub: false, .. })
    }
}

/// What a module declares: every label, public and private, in each namespace, with its visibility. What a consumer within the module's subtree resolves through where the export view holds nothing, and what tells a private name from an absent one.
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
    // The root is no name, and a name of the root's own is no method: a method stands in its concept's namespace, below the module declaring it.
    if target.is_root() || target.is_single() {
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

/// Whether what was read of the units in scope declares `target`, a binding where `binding` and a module otherwise, one a unit is mounted at among them, which no line declares: a name nothing declares is one an item the parser could not read may have ([`Held::supposed`]).
pub fn declared(table: &Scoped<'_, ModuleInfo>, target: &Qualifier, binding: bool) -> bool {
    if !binding && table.get(target).is_some() {
        return true;
    }

    !target.is_root()
        && table
            .get(&target.without_last())
            .is_some_and(|info| info.declares(target.last(), binding).is_some())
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

    /// Declare `label` as the namespace of a family or a concept the parser could not read.
    pub(super) fn insert_broken_child(&mut self, label: &Label) -> Result<(), Error> {
        if self.children.contains_key(label.as_str()) {
            return Err(duplicate(label));
        }

        self.children.insert(label.to_string(), ChildInfo::Broken);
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

/// What the declaration being lowered mints from and has written: its binders, the keys of its holes and sorts, and its sites — everything that begins afresh where a source declaration does ([`Context::begin_declaration`]). No term in scope carries a local — a stored unit is refused one — so no binder minted here can alias an identity already there, and what a declaration mints depends on nothing compiled or written before it.
pub struct Declaring {
    // The key of the next hole or goal. `Cell`-backed, as every counter here is, so it survives `Lowerer`'s immutable `&Context` borrow.
    holes: Entropy<usize>,
    // Every binder identity a lowered term closes over. Threaded (not a process-global atomic) for determinism: two runs over the same source must mint the same identities, or terms that should be equal would differ.
    binders: Entropy,
    // The sorts the declaration being lowered wrote — see `WrittenSorts`.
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
    hides: RefCell<Vec<Hiding>>,
    // Where each bare name of the declaration being lowered is written that the module's scope resolved. The declaration's, as its hiding uses are.
    bare: RefCell<Vec<curios_core::Extent>>,
    // Every name the declaration being lowered resolved into a node rather than a term, where it is written. The declaration's, as its written binders are.
    named: RefCell<Vec<(curios_core::Extent, curios_core::Global)>>,
    // Every segment of a path the declaration being lowered writes that reaches a module, where it is written. The declaration's, as its written binders are.
    modules: RefCell<Vec<(curios_core::Extent, Qualifier)>>,
    // Where every contextual word that opened a member of the declaration being lowered stands. The declaration's, as its written binders are.
    words: RefCell<Vec<curios_core::Extent>>,
    // The lints the lowering of the declaration being lowered decided, its last fact being the text as written. The declaration's, as its unread sites are.
    lints: RefCell<Vec<Lint>>,
}

impl Declaring {
    /// Begin afresh. Every field is named, so one added later does not compile until this says what beginning a declaration does to it.
    fn begin(&self) {
        let Self {
            holes,
            binders,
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

        holes.reset();
        binders.reset();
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
                holes: Entropy::new(),
                binders: Entropy::new(),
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
            supposed: RefCell::default(),
        }
    }

    /// Every module body this lowering walked.
    pub fn closed(&self) -> Vec<Qualifier> {
        self.closed.borrow().iter().copied().collect()
    }

    /// What a unit lowered over `baseline` starts from: what the baseline minted, its import scopes and where its declarations lie, which the lowering changes where it lowers a declaration again, and [`Shared::settle`] where it takes one away. The text of the term the baseline closes with is left out: the unit's own is lowered whole, and its text alone is held.
    pub fn over(baseline: &crate::PreparedText) -> Self {
        let shared = Self::new();
        *shared.minted.borrow_mut() = (**baseline.minted()).clone();
        *shared.imports.borrow_mut() = baseline.imports().clone();
        let mut anchors = baseline.anchors().clone();
        let entry = curios_core::Anchor::of(curios_core::Anchored::Entry);
        for (stamp, _) in anchors.texts_of(entry) {
            anchors.forget_text(entry, stamp);
        }
        *shared.anchoring.anchors.borrow_mut() = anchors;

        shared
    }

    /// Take out of what a unit lowered over a baseline started from what the baseline holds and the unit does not: every name `dropped`, every text `gone` and every module body of `removed`, which the unit no longer declares, is forgotten.
    pub fn settle(
        &self,
        dropped: &BTreeSet<curios_core::Global>,
        gone: &[(curios_core::Anchor, u32)],
        removed: &[Qualifier],
    ) {
        let mut minted = self.minted.borrow_mut();
        let mut imports = self.imports.borrow_mut();
        let mut anchors = self.anchoring.anchors.borrow_mut();
        for name in dropped {
            minted.forget(name);
            imports.forget(name);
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

/// What the lowering of one module body reads and writes. `table` and `public` are frozen interface views every nested context shares. `qualifiers` and `bindings` are the body's lexical scope: every name it declares, put in before its first item is lowered, and what each `use` imports, from where the line stands.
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
    in_scope: Vec<Import>,
    // What this body's `use` and `mod` lines name, where they write it, in the order they are written: the body's alone, as its scope is.
    lines: Vec<LineName>,
    // Per lexical scope, the site each imported label came through — a reference resolving through a label marks its site used. Declarations enter `bindings` and `qualifiers` without a site, so nothing marks for them.
    current_site: Option<usize>,
    binding_sites: HashMap<String, usize>,
    qualifier_sites: HashMap<String, usize>,
    // Where each qualifier and each binding of this scope was claimed, for the claims a place was written for: what a second claim of the label is shown.
    qualifier_claims: HashMap<String, Span>,
    binding_claims: HashMap<String, Span>,
    // Whether this scope may hold a name nothing says: its module may ([`lost`]), or a `use` above globs a module that may.
    lost: bool,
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
            lost: lost(public, &Qualifier::empty()),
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
            lost: lost(self.public, &self.prefix.with(label)),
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
    pub fn hiding(&self, hiding: Hiding) {
        self.shared.declaring.hides.borrow_mut().push(hiding);
    }

    /// Record that the declaration being lowered names `name` at `at` by a node no lowered term holds the place of ([`Mints::named`]).
    pub fn named(&self, at: curios_core::Extent, name: curios_core::Global) {
        self.shared.declaring.named.borrow_mut().push((at, name));
    }

    /// Record `lint`, which the lowering decided of the declaration being lowered ([`Mints::lints`]).
    pub fn lint(&self, lint: Lint) {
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

    // Record where the declaration being lowered writes the bare name `name`, which the module's scope resolved ([`Mints::bare`]), where what a resolution reads is recorded.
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

    /// A reference was *written* as `name`: the mount its written path lies in is reached — the one its head names for an absolute path, and for a relative one this body's own, since another unit is reached by its slash alone. The empty prefix owns every name nothing else claims, and is recorded like any other; the consumer knows which prefixes it asked about.
    ///
    /// **The path the reader wrote, never the one it resolved to.** A re-export means the two differ: `/b/m` may be `pub use /c/{mod m}`, so resolving `use /b/m/{x}` lands in `/c`, and a record of the *target* would say the program never reached `/b`, the one dependency it names. What a declared dependency is answerable to is what the reader spelled, which is also the only thing they can change.
    fn note_written(&self, name: &Name) {
        let root = match (name.is_abs(), name.qualifier().segments().first()) {
            (true, Some(head)) => Qualifier::from([head.as_str()]),
            // The root itself, whose own declarations are what `use /*` brings in.
            (true, None) => Qualifier::empty(),
            (false, _) => self.prefix,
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

    // The target this module reaches through what `parent` holds under `label`, read through [`Context::held`]: where nothing read holds the label, the name an item the parser could not read may have declared there.
    fn step(&self, parent: &Qualifier, label: &str, binding: bool) -> Option<Qualifier> {
        let held = self.held(parent, label, binding);

        held.seen(&self.prefix, parent, label)
            .or_else(|| held.supposed(self.public, parent, label))
    }

    // The child module and the binding this module reaches through what `parent` holds under `label`: what is read there of either, and only where neither is, what an item the parser could not read may have declared, which may be both.
    fn steps(&self, parent: &Qualifier, label: &str) -> (Option<Qualifier>, Option<Qualifier>) {
        let (module, binding) = (
            self.held(parent, label, false),
            self.held(parent, label, true),
        );
        let read = (
            module.seen(&self.prefix, parent, label),
            binding.seen(&self.prefix, parent, label),
        );
        if read.0.is_some() || read.1.is_some() {
            return read;
        }
        let supposed = module
            .supposed(self.public, parent, label)
            .and(binding.supposed(self.public, parent, label));

        (supposed, supposed)
    }

    // What this body's scope binds `label` to, a binding where `binding` and a module otherwise, the read recorded: the one way resolution reads its body's scope. Where it binds the label to nothing and may hold a name nothing says, the name is the one its module would have.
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
        .or_else(|| self.lost.then(|| self.prefix.with(label)))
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
    pub fn placed(&self, span: &Span, term: Lowered) -> Lowered {
        match self.extent(span) {
            Some(extent) => term.with_extent(extent),
            None => term,
        }
    }

    /// What has been minted since [`Context::begin_declaration`].
    pub fn mints(&self) -> Mints {
        Mints {
            island: self.island(),
            binders: self.shared.declaring.binders.count(),
            unbound: self.shared.declaring.unbound.borrow().clone(),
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

    /// A hole the declaration being lowered writes, under a key of its own.
    pub fn hole(&self) -> Lowered {
        Lowered::lowered_hole(HoleKey(self.shared.declaring.holes.fresh()))
    }

    /// A goal `?` the declaration being lowered writes, under a key of its own.
    pub fn goal(&self) -> Lowered {
        Lowered::lowered_goal(HoleKey(self.shared.declaring.holes.fresh()))
    }

    /// The sort written at `span` as `form`: one for each written sort, shared by every lowering of its text under one role, and refused for a `Sort` where no caller states it ([`SortSite`]). A `Sort` whose text was lowered in a signature is taken wherever that text is lowered again, as a parameter's annotation is under the lambda its definition is.
    pub fn sort(&self, span: Option<&Span>, form: curios_core::SortForm) -> Result<Lowered, Error> {
        let sorts = &self.shared.declaring.sorts;
        if let Some(span) = span
            && let Some(sort) = sorts.allocations.borrow().get(span)
        {
            assert_eq!(
                sort.role,
                self.universe_role(),
                "one written sort was lowered under conflicting universe roles"
            );
            return Ok(Lowered::lowered_sort(sort.clone()));
        }
        // A `Sort` with no span is one the compiler built, in `/sys`: it stands in a signature by construction, and is lowered again, at no span to find it by, under the lambda its declaration is.
        if form == curios_core::SortForm::Sort
            && span.is_some()
            && let Some(site) = sorts.site.get().refused()
        {
            return Err(Error::SortOutsideSignature { site });
        }

        let sort = self.keyed_sort(span, form);
        if let Some(span) = span {
            sorts
                .allocations
                .borrow_mut()
                .insert(span.clone(), sort.clone());
        }

        Ok(Lowered::lowered_sort(sort))
    }

    /// A sort the lowering builds rather than reads, at no span: one of its own, which nothing refuses.
    pub fn built_sort(&self, form: curios_core::SortForm) -> Lowered {
        Lowered::lowered_sort(self.keyed_sort(None, form))
    }

    /// The next sort of the declaration being lowered, written at `span` as `form` under the role and in the site its lowering stands in.
    fn keyed_sort(&self, span: Option<&Span>, form: curios_core::SortForm) -> LoweredSort {
        let sorts = &self.shared.declaring.sorts;

        LoweredSort {
            key: SortKey(sorts.keys.fresh()),
            form,
            role: self.universe_role(),
            written: span.map(|_| match sorts.site.get() {
                SortSite::Local => SortPlace::Local,
                _ => SortPlace::TopLevel,
            }),
        }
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
    /// A `satisfy` declaration is anonymous by design, so it gets an identity rather than a manufactured name — see [`curios_core::Global::Witness`]. This one tells it from its module's others while the unit is lowered and no longer: the name it keeps is what its signature spells (`witness_names`), and a witness whose signature spells nothing keeps this one only as far as the refusal that names it.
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
    /// Every binder a lowered term closes over comes from here, including the continuation binders `!` desugaring introduces. `curios-elab` mints more while elaborating and starts its counter above this declaration's count ([`Mints::binders`]), so the two sources share one identity space per declaration without colliding.
    pub fn fresh_binder(&self, hint: Option<&str>) -> curios_core::Free {
        curios_core::Free::local(self.shared.declaring.binders.fresh(), hint)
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

    /// Say of the name `binder` was minted for, which nothing in scope answers, that a `let` further down its block binds it, to a function where `function`. That binding is what was meant, so what was guessed at goes.
    pub fn bound_below(&self, binder: &curios_core::Free, function: bool) {
        let mut unbound = self.shared.declaring.unbound.borrow_mut();
        let failure = unbound
            .get_mut(binder)
            .expect("a name nothing answers is filed as its binder is minted");
        failure.missing = curios_core::Missing::Below { function };
        failure.meant.clear();
        failure.elsewhere.clear();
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

    // Why the bare name `label`, sought as `sought`, resolved to nothing in this module's scope: the nearest name among `locals`, the binders in scope where it was written, and the scope's own bindings, and the bindings that carry the label ([`Context::unresolved_here`]).
    fn unresolved_bare<'l>(
        &'l self,
        label: &str,
        sought: curios_core::Sought,
        locals: impl Iterator<Item = &'l str>,
    ) -> curios_core::Unresolved {
        let scope = locals.chain(self.bindings.keys().map(String::as_str));

        self.unresolved_here(label, sought, nearest(label, scope), true)
    }

    // Why the head `label` of a relative path names no module of this scope: [`Context::unresolved_bare`] for the qualifiers it holds.
    fn unresolved_head(&self, label: &str) -> curios_core::Unresolved {
        let scope = self.qualifiers.keys().map(String::as_str);

        self.unresolved_here(
            label,
            curios_core::Sought::Module,
            nearest(label, scope),
            false,
        )
    }

    // Why `label`, sought as `sought` in this scope, resolved to nothing: `near`, the name of the scope nearest to it, and each way to one that carries the label, a binding where `binding` and a module otherwise. The ways through a module declared or imported there are what a reader writes there, and each public one elsewhere ([`carriers`]), which takes an import or the absolute path, is told beside them, save one that comes to what they do.
    fn unresolved_here(
        &self,
        label: &str,
        sought: curios_core::Sought,
        near: Option<&str>,
        binding: bool,
    ) -> curios_core::Unresolved {
        let held = |module: &Qualifier| match binding {
            true => visible_binding(self.public, self.table, &self.prefix, module, label),
            false => visible_child(self.public, self.table, &self.prefix, module, label),
        };
        let through = self
            .qualifiers
            .iter()
            .filter_map(|(name, module)| Some((format!("{name}/{label}"), held(module)?)))
            .collect::<BTreeMap<_, _>>();

        let carried = match binding {
            true => curios_core::Sought::Binding,
            false => curios_core::Sought::Module,
        };
        let elsewhere = carriers(
            self.public,
            self.table,
            self.reach,
            &self.prefix,
            label,
            carried,
        )
        .into_iter()
        .filter(|path| {
            let target = held(&path.without_last());

            !through.values().any(|reached| Some(*reached) == target)
        })
        .collect();

        curios_core::Unresolved {
            segment: label.to_string(),
            sought,
            within: None,
            missing: curios_core::Missing::Absent,
            unlinked: match binding {
                true => None,
                false => self
                    .reach
                    .unlinked(self.table, &self.prefix, &self.prefix, label),
            },
            meant: near
                .map(str::to_string)
                .into_iter()
                .chain(through.into_keys())
                .collect(),
            elsewhere,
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
                self.reach,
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
    // **What is guarded is the reach the author spelled, not where the name they wrote happens to live.** An absolute path names its root outright and is guarded there. A relative one starts at a module this unit declares, which it may name, or at one a `use` put in scope: that `use` was vetted where it was written, against the facade the standard library offers, and a type re-exported out of an internal root carries its constructors with it. Walking into them is reaching through the facade rather than past it, so `True/qed` under `use /std/{True}` is the consumer's to write even though the declaration sits in `/sys`.
    fn resolve_module_steps(&self, name: &Name, upto: usize) -> Result<Vec<Qualifier>, Error> {
        let segments = name.qualifier().segments();

        let resolved = if name.is_abs() {
            // The root the path names is its head; a re-export the walk passes through past it is the facade's to give.
            let first = upto.min(1);
            let mut reached = self.walk_children(Qualifier::empty(), &segments[..first])?;
            for head in &segments[..first] {
                self.guarded(head, name)?;
            }
            let root = reached.last().copied().unwrap_or_else(Qualifier::empty);
            reached.extend(self.walk_children(root, &segments[first..upto])?);
            reached
        } else {
            let head = name.head();
            let start = self
                .bound(head, false)
                .ok_or_else(|| Error::unresolved(self.unresolved_head(head), false))?;
            self.note_qualifier_use(head);

            let mut reached = vec![start];
            reached.extend(self.walk_children(start, &segments[1..upto])?);
            reached
        };

        Ok(resolved)
    }

    // Refuse a reach into a root this unit may not name: `head`, the first segment of the absolute path `name`, as a name that does not resolve is refused, for the reason the reach gives ([`out_of_reach`]).
    fn guarded(&self, head: &str, name: &Name) -> Result<(), Error> {
        let root = Qualifier::from([head]);
        let Some(missing) = self.reach.refused(root.segments()) else {
            return Ok(());
        };

        // What was reached for under the root: the segment written after it, a module where more follow, and either a module or a binding where it is the name's last.
        let written = name.qualifier().segments();
        let wanted = written.get(1).map(|next| {
            let sought = match written.len() {
                2 => curios_core::Sought::Either,
                _ => curios_core::Sought::Module,
            };

            (next.as_str(), sought)
        });

        Err(Error::unresolved(
            out_of_reach(
                self.public,
                self.table,
                self.reach,
                &self.prefix,
                root.segments(),
                missing,
                wanted,
            ),
            false,
        ))
    }

    // Refuse the module a `use` selects by the last segment of `name`, out of `parent`, where it is a unit this one may not name: `use /{sys}` names the root it reaches as `/sys/Nat` does, and no guard of the steps before it sees it.
    fn selected(&self, parent: &Qualifier, name: &Name) -> Result<(), Error> {
        match parent.is_root() {
            true => self.guarded(name.last(), name),
            false => Ok(()),
        }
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
                self.bring_module(target, label)?;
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
                self.bring_binding(target, label)?;
                Ok(target)
            }
            None => Err(self.unresolved_step(parent, label, curios_core::Sought::Binding, true)),
        }
    }

    // Import both the module and binding slots of `label` — used by glob and the `Both` group item. Either or both may be absent, a module `left` leaves out among them.
    fn import_dual_label(
        &mut self,
        parent: &Qualifier,
        label: &str,
        left: bool,
    ) -> Result<UseResolved, Error> {
        let (module, binding) = self.steps(parent, label);
        let module = module.filter(|_| !left);

        let mut result = UseResolved {
            module: None,
            binding: None,
        };

        if let Some(target) = module {
            self.bring_module(target, label)?;
            result.module = Some(target);
        }

        if let Some(target) = binding {
            self.bring_binding(target, label)?;
            result.binding = Some(target);
        }

        Ok(result)
    }

    // Bring the module `target` into this scope as `label` for the `use` being resolved, where the scope takes it ([`Context::takes`]).
    fn bring_module(&mut self, target: Qualifier, label: &str) -> Result<(), Error> {
        if !self.takes(&target, label, false) {
            return Ok(());
        }
        self.insert_scope(label.to_string(), self.site_span().as_ref(), target)?;
        if let Some(site) = self.current_site {
            self.qualifier_sites.insert(label.to_string(), site);
        }
        self.record_module_import(&target, label);

        Ok(())
    }

    // Bring the binding `target` into this scope as `label`, as [`Context::bring_module`] brings a module.
    fn bring_binding(&mut self, target: Qualifier, label: &str) -> Result<(), Error> {
        if !self.takes(&target, label, true) {
            return Ok(());
        }
        self.insert_binding(label.to_string(), self.site_span().as_ref(), target)?;
        if let Some(site) = self.current_site {
            self.binding_sites.insert(label.to_string(), site);
        }
        self.record_import(&target, label.to_string());

        Ok(())
    }

    // Whether this scope takes `target` as `label` from the `use` being resolved, a binding where `binding` and a module otherwise. A name an item the parser could not read may have declared conflicts with none, as an export of one does: what that item declares is not known, so the label is the other claim's, whichever was written first. What reads the label may have meant either, so the line that gave way is told as used.
    fn takes(&mut self, target: &Qualifier, label: &str, binding: bool) -> bool {
        let (claims, sites) = match binding {
            true => (&self.bindings, &self.binding_sites),
            false => (&self.qualifiers, &self.qualifier_sites),
        };
        let Some(held) = claims.get(label) else {
            return true;
        };
        let (taken, gave_way) = match (
            declared(self.table, held, binding),
            declared(self.table, target, binding),
        ) {
            (true, true) => return true,
            (_, false) => (false, self.current_site),
            (false, true) => (true, sites.get(label).copied()),
        };

        if let Some(site) = gave_way {
            self.use_site(site);
        }
        if taken {
            match binding {
                true => {
                    self.bindings.remove(label);
                    self.binding_claims.remove(label);
                }
                false => {
                    self.qualifiers.remove(label);
                    self.qualifier_claims.remove(label);
                }
            }
        }

        taken
    }

    // Record that the binding `target` is in scope of this body under `spelling`, from here on, as it was written: which of two spellings of one binding a reader is shown is decided where one is spelled (`spell`).
    fn record_import(&mut self, target: &Qualifier, spelling: String) {
        self.record(Import::Binding {
            global: curios_core::Global::Authored(*target),
            spelling,
        });
    }

    // Record that the module imported under `label` is in scope of this body, from here on: its public bindings are, each spelled through the label — `Eq/cong` for `use /std/{Eq}` — and which they are is the module's interface to say, read where the unit is assembled (`module_members`), never here. Its direct bindings are listed for what a goal may be offered; a member further down is spelled through the same label, from the paths the units give it (`spell`), so nothing is recorded of it here.
    fn record_module_import(&mut self, module: &Qualifier, label: &str) {
        self.record(Import::Module {
            module: *module,
            label: label.to_string(),
        });
    }

    fn record(&mut self, import: Import) {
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

    /// Snapshot the imports in scope of this body as the view of the declaration `owner` — what a goal inside it may be offered, and what a page resolves the names in its signature through. `None` is the entrypoint tail, which closes the root body.
    ///
    /// Keyed by `Global` rather than by `Qualifier`, because a `satisfy` is anonymous: its identity is a `Global::Witness` and there is no name to hand over. Every other declaration wraps its own qualifier at the call site.
    pub fn record_import_scope(&self, owner: Option<&curios_core::Global>) {
        let mut imports = self.shared.imports.borrow_mut();
        let in_scope = InScope {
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
            self.selected(&parent, name)?;
            let target = self.import_module_label(&parent, &label)?;
            self.note_written(name);
            Ok((reached, target))
        })();
        let (reached, target) = result.map_err(|e| attach(e, name))?;
        let selected = self.line_named(target);
        self.note_line(name, &reached, selected.as_slice(), from);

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
            &[LineNamed::Declaration(curios_core::Global::Authored(
                target,
            ))],
            from,
        );

        Ok(target)
    }

    pub fn resolve_both_use(&mut self, name: &Name) -> Result<UseResolved, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let (reached, label) = self.resolve_parent_steps(name)?;
            let parent = reached.last().copied().unwrap_or_else(Qualifier::empty);
            // A unit this one may not name is passed over as a private module is, for a binding of the label, and refused where there is none.
            let refused = self.selected(&parent, name);
            let resolved = self.import_dual_label(&parent, &label, refused.is_err())?;
            if resolved.module.is_none() && resolved.binding.is_none() {
                refused?;
                return Err(self.unresolved_step(
                    &parent,
                    &label,
                    curios_core::Sought::Either,
                    true,
                ));
            }
            self.note_written(name);
            Ok((reached, resolved))
        })();
        let (reached, resolved) = result.map_err(|e| attach(e, name))?;
        let declaration = resolved
            .binding
            .map(|binding| LineNamed::Declaration(curios_core::Global::Authored(binding)));
        let module = resolved.module.and_then(|module| self.line_named(module));
        let selected = declaration.into_iter().chain(module).collect::<Vec<_>>();
        self.note_line(name, &reached, &selected, from);

        Ok(resolved)
    }

    /// A glob `use a/b/*` names a module directly and imports every public child and binding it exposes (including its re-exports), each under its own label.
    pub fn resolve_glob(&mut self, name: &Name) -> Result<Vec<(String, UseResolved)>, Error> {
        let from = self.in_scope.len();
        let result = (|| {
            let reached = self.resolve_module_steps(name, name.qualifier().segments().len())?;
            let module = reached.last().copied().unwrap_or_else(Qualifier::empty);
            let lost = lost(self.public, &module);
            let interface = match self.exports(&module) {
                None if !lost => {
                    return Err(Error::Module(ModuleError::NotFound {
                        path: module.join(),
                    }));
                }
                exported => exported,
            };
            // What the glob brings in is not known, so a name missed past it may be one it did, and nobody can say that nothing reads it.
            if lost {
                self.lost = true;
                if let Some(site) = self.current_site {
                    self.use_site(site);
                }
            }

            let mut labels = interface
                .into_iter()
                .flat_map(|interface| interface.children.keys().chain(interface.bindings.keys()))
                .cloned()
                .collect::<Vec<_>>();
            labels.sort();
            labels.dedup();

            let imported = labels
                .into_iter()
                .map(|label| {
                    // The root lists every unit beside its own declarations, and is asked for those alone.
                    let unit = module.is_root() && self.reach.mounted(&module.with(&label));
                    let resolved = self.import_dual_label(&module, &label, unit)?;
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

    // What a line names where it names the module `module`: the family or the concept whose namespace it is, or the module, and nothing where nothing read says which it is.
    fn line_named(&self, module: Qualifier) -> Option<LineNamed> {
        self.reached_kind(module).map(|reached| match reached {
            Reached::Namespace(namespace) => {
                LineNamed::Declaration(curios_core::Global::Authored(namespace))
            }
            Reached::Module(module) => LineNamed::Module(module),
        })
    }

    // Record what the `use` line being resolved writes of the path `name`, `reached` being the module each segment before the last reaches: each such segment, and the last naming each of `selected`, where the line writes it, the last stating the body's imports the line made from `from` on ([`curios_surface::LineRole::Brings`]). A glob selects nothing: its path names the module it brings the members of, and its last segment states them.
    fn note_line(
        &mut self,
        name: &Name,
        reached: &[Qualifier],
        selected: &[LineNamed],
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
        let brings = LineRole::Brings {
            from: count(from),
            to: count(self.in_scope.len()),
        };
        let spans = name.segment_spans();
        // A glob's path is modules to its last segment, which is what brings its names in.
        let bringing = spans.len().saturating_sub(1);
        let mut written = spans
            .iter()
            .zip(reached)
            .enumerate()
            .filter_map(|(index, (span, module))| {
                let role = match index == bringing {
                    true => brings,
                    false => LineRole::Reaches,
                };
                Some((span.clone(), self.line_named(*module)?, role))
            })
            .collect::<Vec<_>>();
        if let Some(last) = spans.get(reached.len()) {
            written.extend(selected.iter().map(|names| (last.clone(), *names, brings)));
        }
        for (span, names, role) in written {
            if let Some(at) =
                span.and_then(|span| self.shared.anchoring.line(self.prefix, &line, &span))
            {
                self.lines.push(LineName { at, names, role });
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
        self.lines.push(LineName {
            at,
            names: LineNamed::Module(module),
            role: LineRole::Declares,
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
            // A segment that reaches what an item that was not read may have declared names nothing a place there could answer.
            let Some(kind) = self.reached_kind(*module) else {
                continue;
            };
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

    // What `module`, which a walk reached, is: a declaration's namespace — a family's or a concept's — or a module a `mod` line declares, read as resolution reads a member. `None` for one no declaration that was read makes.
    fn reached_kind(&self, module: Qualifier) -> Option<Reached> {
        if module.is_root() {
            return Some(Reached::Module(module));
        }
        let held = self.held(&module.without_last(), module.last(), false);

        match held.declared? {
            Declares::Child(
                ChildInfo::InductConstructors { .. } | ChildInfo::ConceptMethods { .. },
            ) => Some(Reached::Namespace(module)),
            Declares::Child(ChildInfo::Ordinary { .. }) => Some(Reached::Module(module)),
            Declares::Child(ChildInfo::Broken) | Declares::Binding(_) => None,
        }
    }

    /// Whether the walk of the path `lookup` reaches `reached` where this context stands, as [`Context::answers`] asks a name again.
    pub fn reaches(&self, lookup: &Lookup, reached: &Reached) -> bool {
        let name = Name::new(lookup.absolute, lookup.path);
        let walked = self.quietly(|| {
            let steps = self
                .resolve_module_steps(&name, name.qualifier().segments().len())
                .ok()?;

            self.reached_kind(*steps.last()?)
        });

        walked.as_ref() == Some(reached)
    }

    // What the lowering reads of a name resolved to `target`: a concept's method where `target` is a binding of the namespace a concept declares ([`concept_method`]), and the declaration it is otherwise. Read off what the module holding the namespace holds under its label, through the reading every step takes, so an edit making the namespace another kind's reaches the declaration, and asking it again compares the answer. A target nothing read declares is recorded as one an item that was not read may have, for what reads it to be withheld.
    fn found(&self, target: Qualifier) -> Found {
        if !declared(self.table, &target, true) {
            self.shared.supposed.borrow_mut().insert(target);
        }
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

    /// Resolve a qualified/absolute term reference to its canonical binding target, reading the frozen public interfaces, and answer what the lowering reads of it.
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

    /// What the module's scope binds under the bare name `name` where a binder of the declaration hides it, asked in a trace of its own: no use of the name reaches it, so it is no read of the scope and no `use` is used by it, here or where a later lowering keeps the declaration. A scope that binds nothing under the name is an answer too, so a name the module gains under it lowers the declaration again.
    pub fn hidden(&self, name: &Name) -> Option<Found> {
        let found = self.beneath(name.head());
        self.shared.anchoring.journal.borrow_mut().hidden.record(
            Lookup {
                absolute: name.is_abs(),
                path: *name.qualifier(),
            },
            found,
        );

        found
    }

    /// Whether what the module's scope binds under the bare name `lookup`, which a binder hides, is `found` where this context stands, as [`Context::answers`] asks a name again.
    pub fn hides(&self, lookup: &Lookup, found: Option<Found>) -> bool {
        self.quietly(|| self.beneath(lookup.path.head())) == found
    }

    // What the module's scope binds under `label`, as the lowering reads it. The scope is the body's, whose every declaration is asked again where it moved, so its read is not recorded; what the module holding the target says of it is.
    fn beneath(&self, label: &str) -> Option<Found> {
        let target = self.bindings.get(label).copied()?;

        Some(self.found(target))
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
        journal.hidden = curios_core::Trace::default();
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

/// [`duplicate`] for a label a structure already declares as a *field*. A field is not a module declaration — it occupies a slot in the structure's telescope and never reaches an inserter — so it needs its own refusal, and the message says so.
pub fn duplicate_field(label: &Label) -> Error {
    located(
        Error::DuplicateField {
            label: label.to_string(),
        },
        label,
    )
}

// A refusal placed at the word it is about. A label the compiler spelled rather than parsed carries no span and reports unlocated, which is right for the one caller that has none: a mount claims a prefix on no source line.
pub(super) fn located(error: Error, label: &Label) -> Error {
    match label.span() {
        Some(span) => error.at(span.clone()),
        None => error,
    }
}
