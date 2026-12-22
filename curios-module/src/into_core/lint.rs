//! `unused-declaration`, decided and worded here: each declaration nothing reaches from the unit's roots, a fact resolution alone establishes.
//!
//! Reachability rather than a reference count, so a private definition used only by itself, or only by another dead one, is dead. The roots are what the unit hands out, runs or keeps: every binding of a module reachable through `pub` children from a mount the unit claims — read off the public interfaces, so a re-export out of a private child counts as the facade it is — every test, every witness, every declaration its author keeps unused by a `_` prefix on its name, every declaration the procedure that proves a bound may write into a proof, which elaboration writes after this walk and no declaration names ([`EntailmentSyntax::targets`](curios_common::EntailmentSyntax::targets)), and the entrypoint tail. The edges are what was taken of each item where it was lowered ([`LoweredItem::reaches`]): a definition's free names, plus what its registry entry mentions. A constructor is a name its family's item declares, so a use of one reaches the family, and a method is reached through its concept; neither is reported, and neither is a root of its own.
//!
//! A private module none of whose declarations is reachable is reported once, at the `mod`, and its members are not: the fix is one deletion, and one line says so.

use {
    super::{FlatItem, LoweredItem, ModuleInfo, PublicInterface, Scoped, module_of, owner_of},
    curios_common::{Mount, Qualifier, Span, SyntaxRegistry},
    curios_surface::{Lint, LintKind, Lowered},
    curios_tracing::profile,
    std::collections::{BTreeSet, HashMap, HashSet},
};

/// What the walk is asked over: the unit's items and the tables the roots and the report are read from.
pub struct Declarations<'a> {
    pub items: &'a [FlatItem],
    /// What was taken of each item where it was lowered — see [`LoweredItem`].
    pub facts: &'a [&'a LoweredItem],
    pub entry: Option<&'a curios_core::Entrypoint<Lowered>>,
    pub table: &'a Scoped<'a, ModuleInfo>,
    pub public: &'a Scoped<'a, PublicInterface>,
    /// The prefixes this unit claims — where the walk over public modules starts.
    pub own: &'a [Mount],
    /// Where each `mod` the unit declares was written, by the module it declares.
    pub mod_spans: &'a HashMap<Qualifier, Span>,
    /// Where in its parent's namespace a module's lint stands.
    pub place_module: &'a dyn Fn(&Qualifier) -> Option<curios_core::Extent>,
    /// The names the compiler writes, of which the prover's are roots.
    pub syntax: &'a SyntaxRegistry,
}

/// Every `unused-declaration` lint of the unit, in item order.
pub fn unused_declarations(declarations: &Declarations<'_>) -> Vec<Lint> {
    profile!("unused_declarations");
    let Declarations {
        items,
        facts,
        entry,
        table,
        public,
        own,
        mod_spans,
        place_module,
        syntax,
    } = declarations;

    let nodes = (0..items.len()).collect::<Vec<_>>();
    let owner = owner_of(items, &nodes);

    let mut reached = HashSet::new();
    let mut pending = Vec::new();
    let root = |global: &curios_core::Global, pending: &mut Vec<usize>| {
        if let Some(&node) = owner.get(global) {
            pending.push(node);
        }
    };

    for target in exported_bindings(public, own) {
        root(&curios_core::Global::Authored(target), &mut pending);
    }
    for (node, item) in items.iter().enumerate() {
        if item.declared().any(|(name, declared)| {
            matches!(
                declared,
                curios_core::Declared::Witness | curios_core::Declared::Test
            ) || (is_reportable(declared) && name.qualifier().is_some_and(kept))
        }) {
            pending.push(node);
        }
    }
    for name in prover_roots(syntax) {
        root(&name, &mut pending);
    }
    if let Some(entry) = entry {
        for global in entry.reaches() {
            root(&global, &mut pending);
        }
    }

    while let Some(node) = pending.pop() {
        if !reached.insert(node) {
            continue;
        }
        for name in &facts[node].reaches {
            root(name, &mut pending);
        }
    }

    // A declaration the reader wrote, by the name it was written under and where that name stands: what the lint may report.
    let dead = items
        .iter()
        .zip(facts.iter())
        .enumerate()
        .filter(|(node, _)| !reached.contains(node))
        .flat_map(|(_, (item, lowered))| item.declared().zip(&lowered.definitions))
        .filter(|((_, declared), _)| is_reportable(*declared))
        .filter_map(|((name, _), declared)| Some((name, declared.label.as_ref()?)))
        .collect::<Vec<_>>();
    let live = items
        .iter()
        .enumerate()
        .filter(|(node, _)| reached.contains(node))
        .flat_map(|(_, item)| item.declared())
        .filter(|(_, declared)| is_reportable(*declared))
        .filter_map(|(name, _)| module_of(&name))
        .collect::<Vec<_>>();

    // A private module every reportable declaration of which is dead is reported once, and its subtree is folded into it. Ancestors first, so a dead module inside a dead module is folded too.
    let mut dead_modules = BTreeSet::new();
    let mut modules = mod_spans.keys().collect::<Vec<_>>();
    modules.sort_by_key(|module| module.segments().len());
    for module in modules {
        let private = table
            .get(&module.without_last())
            .and_then(|parent| parent.get_child(module.last()))
            == Some(false);
        let within = |declaring: &Qualifier| declaring.is_within(module);
        let has_dead = dead
            .iter()
            .filter_map(|(name, _)| module_of(name))
            .any(|declaring| within(&declaring));
        let has_live = live.iter().any(within);
        let folded = dead_modules
            .iter()
            .any(|dead: &Qualifier| module.is_within(dead));
        if private && has_dead && !has_live && !folded {
            dead_modules.insert(*module);
        }
    }

    let mut lints = dead_modules
        .iter()
        .map(|module| unused_module(module, place_module(module)))
        .collect::<Vec<_>>();
    lints.extend(
        dead.iter()
            .filter(|(name, _)| {
                !module_of(name).is_some_and(|declaring| {
                    dead_modules.iter().any(|dead| declaring.is_within(dead))
                })
            })
            .map(|(name, label)| unused_declaration(name, **label)),
    );
    lints
}

/// A declaration nothing reaches, underlined at the name it was written under. Deleted, made part of what the unit hands out by `pub`, or kept unused on purpose by a `_` prefix.
pub fn unused_declaration(name: &curios_core::Global, at: curios_core::Extent) -> Lint {
    let name = name.qualifier().map_or("", Qualifier::last);
    Lint::unused(
        LintKind::UnusedDeclaration,
        Some(at),
        "declaration",
        name,
        format_args!("delete it, make it `pub`, or name it `_{name}` to keep it unused"),
    )
}

/// A private module none of whose declarations anything reaches, underlined at its `mod`: one deletion removes them all, so its declarations are not reported.
pub fn unused_module(module: &Qualifier, at: Option<curios_core::Extent>) -> Lint {
    Lint::unused(
        LintKind::UnusedDeclaration,
        at,
        "module",
        module.last(),
        "delete it or make it `pub`",
    )
}

/// Every declaration the procedure that proves a bound may write into a proof, which elaboration writes after the lowering and no declaration names ([`EntailmentSyntax::targets`](curios_common::EntailmentSyntax::targets)): each a root wherever it stands, of the walk here and of a unit's [`Reachability`](super::Reachability).
pub fn prover_roots(syntax: &SyntaxRegistry) -> BTreeSet<curios_core::Global> {
    syntax
        .entailment
        .targets(syntax.equality, syntax.conjunction, syntax.eql)
        .map(|name| curios_core::Global::Authored(name.qualifier()))
        .collect()
}

/// Whether a `_` prefix on its own name keeps the declaration at `name` unused on purpose, which makes it a root, so what it reads is used. A module's name keeps nothing.
pub fn kept(name: &Qualifier) -> bool {
    name.last().starts_with('_')
}

/// Whether a definition is one the reader declared under its own name: a `let`, a `foreign`, or the type former of an `induct`, `struct` or `concept`. A constructor, a witness and a test are reached through their owner or are roots, and are never reported; a concept's method is its field, and no definition.
fn is_reportable(declared: curios_core::Declared) -> bool {
    declared.is_defined() || declared.is_former()
}

/// The target of every binding a consumer outside the unit can reach: those of every module reachable from a claimed prefix through public children, re-exports included, since that is what the public interfaces record.
fn exported_bindings(public: &Scoped<'_, PublicInterface>, own: &[Mount]) -> Vec<Qualifier> {
    let mut seen = HashSet::new();
    let mut pending = own.iter().map(|mount| mount.prefix).collect::<Vec<_>>();
    let mut targets = Vec::new();

    while let Some(module) = pending.pop() {
        if !seen.insert(module) {
            continue;
        }
        let Some(interface) = public.own().get(&module) else {
            continue;
        };
        targets.extend(interface.bindings.values().map(|entry| entry.target));
        pending.extend(interface.children.values().map(|entry| entry.target));
    }

    targets
}
