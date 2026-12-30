//! What a declaration references: the names the unused-declaration lint follows from one item to the next, and the alias edges a public signature is audited through.
//!
//! Nothing here orders anything. A unit's items leave the lowering as they are written, and which of them elaborates first is elaboration's to say: it asks for each declaration when it is read, and refuses the ones that need one another by name.

use {
    super::{FlatDef, FlatItem},
    curios_common::Span,
    curios_core::Bound,
    curios_surface::{Lowered, Node, SyntaxRegistry, Transient},
    std::collections::{BTreeMap, BTreeSet, HashSet},
};

/// What the unit-wide passes read of one lowered item, taken once, where it is lowered and its terms are open: the passes then read no term, so an item a later lowering keeps answers them as one it lowers does.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct LoweredItem {
    /// Every name the item's declaration references (`node_reference_names`), in the names' order.
    pub reaches: Vec<curios_core::Global>,
    /// What each of its definitions declares, in the item's order.
    pub definitions: Vec<Declared>,
    /// The names it declares beside its definitions, each with where it was written in the text of its declaration: a concept's methods and a family's constructors, which no definition holds.
    pub members: Vec<(curios_core::Global, Option<curios_core::Extent>)>,
    /// Each structure it declares with where it wrote each labelled field in the text of its declaration.
    pub fields: Vec<(curios_core::Global, Vec<(String, curios_core::Extent)>)>,
}

impl LoweredItem {
    /// Each name the item writes with where it is written, `names` being those it declares, in its order: each definition's or former's, then each it names beside them. What a unit's table of where its names are written takes in of an item, and what it takes out.
    pub fn written(
        &self,
        names: &[curios_core::Global],
    ) -> Vec<(curios_core::Global, Option<curios_core::Extent>)> {
        names
            .iter()
            .copied()
            .zip(self.definitions.iter().map(|declared| declared.label))
            .chain(self.members.iter().copied())
            .collect()
    }
}

/// One definition of a lowered item, as the exposure audit and the `unused-declaration` lint read it.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct Declared {
    /// Where its name was written, in the text of its declaration: what the `unused-declaration` lint underlines, and what the unit's anchors place a report about it by (`curios_surface::Anchors::label`). `None` for a definition that was built rather than written.
    pub label: Option<curios_core::Extent>,
    /// The top-level definitions its declared type names, in the order a term lists the declarations it references. Taken of a definition written under its own name alone, the only kind the audit asks of.
    pub signature: Vec<curios_core::Global>,
    /// What it stands for, where it is a type or a bare, transparent alias. A former is neither: its registry entry says what it is.
    pub alias: Option<AliasEdge>,
}

impl LoweredItem {
    /// What the passes read of `item`, whose registry entries `induct_decls` and `struct_decls` already hold. `placed` gives the extent of a span in the text of the declaration the item was lowered from.
    pub(super) fn of(
        item: &FlatItem,
        placed: impl Fn(&Span) -> Option<curios_core::Extent>,
        induct_decls: &BTreeMap<curios_core::Global, curios_core::InductDecl<Lowered>>,
        struct_decls: &BTreeMap<curios_core::Global, curios_core::StructDecl<Lowered>>,
        syntax: &SyntaxRegistry,
    ) -> Self {
        let mut reaches =
            node_reference_names(item, &item.names(), induct_decls, struct_decls, syntax)
                .into_iter()
                .collect::<Vec<_>>();
        reaches.sort();

        let defs = item.defs().iter().map(|def| Declared {
            label: def.span.as_ref().and_then(&placed),
            signature: match written_under_its_name(def) {
                true => globals(&def.type_.mentions()),
                false => Vec::new(),
            },
            alias: alias_of(&def.type_, &def.body),
        });
        let foreign = item.foreign().map(|held| Declared {
            label: held.span.as_ref().and_then(&placed),
            signature: globals(&held.foreign.type_().mentions()),
            alias: None,
        });
        // A former is written under its own name, in the module that declares it.
        let formers = item.nominals().iter().map(|nominal| {
            let former = nominal.former();
            Declared {
                label: nominal.span.as_ref().and_then(&placed),
                signature: globals(&former.type_.mentions()),
                alias: None,
            }
        });

        Self {
            reaches,
            definitions: defs.chain(foreign).chain(formers).collect(),
            members: item
                .nominals()
                .iter()
                .flat_map(|nominal| &nominal.members)
                .map(|(name, span)| (*name, span.as_ref().and_then(&placed)))
                .collect(),
            fields: item
                .nominals()
                .iter()
                .filter(|nominal| !nominal.fields.is_empty())
                .map(|nominal| {
                    let fields = nominal
                        .fields
                        .iter()
                        .filter_map(|(label, span)| Some((label.clone(), placed(span.as_ref()?)?)))
                        .collect();
                    (nominal.name, fields)
                })
                .collect(),
        }
    }
}

/// Whether the source wrote this definition under its own name, in the module that declares it: every one but a witness, which has no authored path.
fn written_under_its_name(def: &FlatDef) -> bool {
    def.name
        .authored()
        .is_some_and(|name| name.scope() == def.island)
}

/// The declarations among `names`. A binder is nobody's dependency: it is introduced and discharged inside the very signature being read.
pub fn globals(names: &curios_core::Mentions) -> Vec<curios_core::Global> {
    names.declarations().copied().collect()
}

/// The full set of names one node's declaration references: the declarations its own terms reference, plus (for a declared inductive/struct) those its registry entry's do. A nominal declaration is wider than its former: a constructor's payload and targets, and a structure's fields, live in the registry entry alone, so a node declaring a registered name references everything its entry does.
pub fn node_reference_names(
    item: &FlatItem,
    declared: &[curios_core::Global],
    induct_decls: &BTreeMap<curios_core::Global, curios_core::InductDecl<Lowered>>,
    struct_decls: &BTreeMap<curios_core::Global, curios_core::StructDecl<Lowered>>,
    syntax: &SyntaxRegistry,
) -> HashSet<curios_core::Global> {
    let mut names = item.declarations_named();
    for name in declared {
        if let Some(induct_decl) = induct_decls.get(name) {
            names.extend(induct_references(induct_decl));
        }
        if let Some(struct_decl) = struct_decls.get(name) {
            names.extend(struct_references(struct_decl));
        }
    }
    names.extend(derived_vocabulary(item, syntax));
    names
}

/// The names a derived witness body will reference once elaboration writes it — the vocabulary of the derivation registered for the concept its signature names, which the `Derive` transient stands for without spelling. References, as the written body's `Var`s would be: a renderer, a concept whose method the body calls or a piece of the string machinery that only a derived witness applies is used. Restricted to the signature's concept so one derivation's names never count for the other's rows, and empty for an item that derives nothing.
///
/// **Every name a body *writes*, and nothing it merely dispatches through.** A concept reached by infix operator is not here and must not be: `==` in the equality body is rebuilt by `elaborate_infix` as a projection off a resolved witness, and `&&` as a match, so neither names a global at all.
fn derived_vocabulary(item: &FlatItem, syntax: &SyntaxRegistry) -> Vec<curios_core::Global> {
    let mut vocabulary = Vec::new();
    for def in item.defs().iter().filter(|def| def.body.has_derive()) {
        let Some(concept) = witness_concept(def).and_then(|name| name.authored().cloned()) else {
            continue;
        };
        let Some(derivation) = syntax
            .derivation_rows()
            .find(|derivation| derivation.concept_field().concept.authored() == concept)
        else {
            continue;
        };
        vocabulary.extend(
            derivation
                .vocabulary(syntax)
                .into_iter()
                .map(curios_core::Global::Authored),
        );
    }
    vocabulary
}

/// The concept a witness row registers into — the head of its signature's terminal concept application, peeled through the premise telescope. Read of the lowered form, where the terminal is a written name or an application of one, and no `StructType` normal form yet.
fn witness_concept(def: &FlatDef) -> Option<curios_core::Global> {
    fn head_of(mut term: &Lowered) -> Option<curios_core::Global> {
        loop {
            match &**term {
                Node::Core(curios_core::Subterm::FuncType(func_type)) => {
                    term = func_type.telescope.terminal();
                }
                Node::Core(curios_core::Subterm::Apply(apply)) => term = &apply.head,
                Node::Core(curios_core::Subterm::Instance(instance)) => return Some(instance.name),
                Node::Transient(Transient::Name(name)) => return Some(*name),
                Node::Core(curios_core::Subterm::StructType(struct_type)) => {
                    return Some(struct_type.name);
                }
                _ => return None,
            }
        }
    }

    matches!(def.kind, curios_core::DefinitionKind::Witness)
        .then(|| head_of(&def.type_))
        .flatten()
}

/// The external references of an inductive registry entry: every declaration its telescopes reference. Binder names (parameters, payload binders) are captured by `Telescope::build` and never appear here; the index types' references also live in the type binding's own signature, but are included for robustness.
fn induct_references(
    induct_decl: &curios_core::InductDecl<Lowered>,
) -> HashSet<curios_core::Global> {
    globals(&induct_decl.arity().mentions())
        .into_iter()
        .chain(
            induct_decl
                .constructors()
                .iter()
                .flat_map(|(_, param)| globals(&param.payload().mentions())),
        )
        .collect()
}

/// The external references of a struct registry entry: every declaration its arity references — its parameter domains and the field telescope they terminate in. Like `induct_references`, this is what makes a struct's type-former node depend on the (e.g. intrinsic) types its fields mention — they live nowhere in the type-former's own body, which is just the `StructType` normal form.
fn struct_references(
    struct_decl: &curios_core::StructDecl<Lowered>,
) -> HashSet<curios_core::Global> {
    globals(&struct_decl.arity.mentions()).into_iter().collect()
}

/// A definition that is a type or an alias: the declaration it stands for, where one heads its body, and, of a type, every top-level name the terms it is written of mention ([`Lowered::written_of`]). A tuple type, a function type and a type a parameter heads stand for no declaration; a type a `match` answers stands for none and states none of the names its arms hold.
#[derive(Debug, Clone)]
#[curios_archive::archived]
pub struct AliasEdge {
    /// Whether the definition is declared as a type, as its own type is written ([`curios_core::Declared::defined`]).
    pub is_type: bool,
    pub target: Option<curios_core::Global>,
    /// Whether whoever writes the alias writes whatever its target does ([`Lowered::reaches_all_of_its_target`]).
    pub whole: bool,
    pub dependencies: Option<Vec<curios_core::Global>>,
}

/// Every top-level name `terms` mention, each once, in the order of the names.
fn names_of(terms: &[&Lowered]) -> Vec<curios_core::Global> {
    terms
        .iter()
        .flat_map(|term| globals(&term.mentions()))
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect()
}

/// The type or the alias a definition of `type_` whose value is `body` is, where it is either.
fn alias_of(type_: &Lowered, body: &Lowered) -> Option<AliasEdge> {
    let target = body
        .direct_type_alias_target(type_)
        .or_else(|| body.transparent_alias_target());
    let is_type = matches!(
        curios_core::Declared::defined(type_),
        curios_core::Declared::Type
    );

    (is_type || target.is_some()).then(|| AliasEdge {
        is_type,
        target,
        whole: body.reaches_all_of_its_target(),
        dependencies: (is_type && !body.is_answered_by_a_match())
            .then(|| names_of(&body.written_of())),
    })
}

/// Every type and every alias among `items`, by the name that is one, read off the facts taken of each.
pub fn aliases<'f>(
    items: impl IntoIterator<Item = (Vec<curios_core::Global>, &'f LoweredItem)>,
) -> Aliases {
    let edges = items
        .into_iter()
        .flat_map(|(names, lowered)| names.into_iter().zip(&lowered.definitions))
        .filter_map(|(name, declared)| Some((name, declared.alias.clone()?)))
        .collect::<BTreeMap<_, _>>();
    let mut sources = BTreeMap::<curios_core::Global, Vec<curios_core::Global>>::new();
    for (name, edge) in &edges {
        if let Some(target) = edge.target {
            sources.entry(target).or_default().push(*name);
        }
    }

    Aliases { edges, sources }
}

/// A unit's types and its bare, transparent aliases: what each stands for, and for each name the aliases that stand for it, which the exposure audit reads an audience through. Made once for the unit and kept with it: a unit lowered over a baseline that changed neither holds the baseline's.
pub struct Aliases {
    edges: BTreeMap<curios_core::Global, AliasEdge>,
    /// The edges read from their targets: for each name, the aliases whose body is that name.
    sources: BTreeMap<curios_core::Global, Vec<curios_core::Global>>,
}

impl Aliases {
    /// What `name` stands for, where it is a type or an alias.
    pub fn edge(&self, name: &curios_core::Global) -> Option<&AliasEdge> {
        self.edges.get(name)
    }

    /// Every alias that reaches `referent`, directly or through another alias. Whoever sees one can ask for what the referent answers at some argument, whether or not they can write it at every one ([`Aliases::showing`]).
    ///
    /// Walked from the name asked, each alias met once, two that stand for one another each reaching both: what an audit reads is then what stands for the names it asks of, where the closure of every name holds the square of a chain.
    pub fn reaching(&self, referent: &curios_core::Global) -> BTreeSet<curios_core::Global> {
        self.standing_for(referent, |_| true)
    }

    /// Every alias by which whoever sees it writes whatever `referent` writes: those of [`Aliases::reaching`] that are whole at each step.
    pub fn showing(&self, referent: &curios_core::Global) -> BTreeSet<curios_core::Global> {
        self.standing_for(referent, |edge| edge.whole)
    }

    /// The aliases that lead to `referent` by edges `followed` admits, itself aside.
    fn standing_for(
        &self,
        referent: &curios_core::Global,
        followed: impl Fn(&AliasEdge) -> bool,
    ) -> BTreeSet<curios_core::Global> {
        let mut standing = BTreeSet::new();
        let mut pending = vec![*referent];
        while let Some(name) = pending.pop() {
            for source in self.sources.get(&name).into_iter().flatten() {
                if self.edges.get(source).is_some_and(&followed) && standing.insert(*source) {
                    pending.push(*source);
                }
            }
        }

        standing
    }
}
