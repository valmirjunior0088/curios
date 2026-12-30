//! `unused-declaration`: each declaration nothing reaches from the unit's roots, a fact resolution alone establishes. What it holds of and how it is worded is here; which declarations the roots reach is [`Reachability`](super::Reachability)'s to decide.
//!
//! Reachability rather than a reference count, so a private definition used only by itself, or only by another dead one, is dead. The roots are what the unit hands out, runs or keeps: every binding of a module reachable through `pub` children from a mount the unit claims — read off the public interfaces, so a re-export out of a private child counts as the facade it is — every test, every witness, every declaration its author keeps unused by a `_` prefix on its name, every declaration the procedure that proves a bound may write into a proof, which elaboration writes after this walk and no declaration names ([`EntailmentSyntax::targets`](curios_surface::EntailmentSyntax::targets)), and the entrypoint tail. The edges are what was taken of each item where it was lowered ([`LoweredItem::reaches`](super::LoweredItem::reaches)): a definition's free names, plus what its registry entry mentions. A constructor is a name its family's item declares, so a use of one reaches the family, and a method is reached through its concept; neither is reported, and neither is a root of its own.
//!
//! A private module none of whose declarations is reachable is reported once, at the `mod`, and its members are not: the fix is one deletion, and one line says so. One that holds a witness or a test, or hands another module's names on by a `pub use`, is read by what no reference to it says, so it is not told whole and its dead declarations are told each by itself.

use {
    curios_common::{Authored, Qualifier},
    curios_surface::{Lint, LintKind, SyntaxRegistry},
    std::collections::BTreeSet,
};

/// A declaration nothing reaches, underlined at the name it was written under. Deleted, kept unused on purpose by a `_` prefix, or, where its module `opens` to the unit's consumers, made part of what the unit hands out by `pub`; elsewhere `pub` hands it out only where a facade globs its module, which is not offered.
pub fn unused_declaration(
    name: &curios_core::Global,
    at: curios_core::Extent,
    opens: bool,
) -> Lint {
    let name = name.authored().map_or("", Authored::label);
    let way_out = match opens {
        true => format!("delete it, make it `pub`, or name it `_{name}` to keep it unused"),
        false => format!("delete it, or name it `_{name}` to keep it unused"),
    };
    Lint::unused(
        LintKind::UnusedDeclaration,
        Some(at),
        "declaration",
        name,
        way_out,
    )
}

/// A private module none of whose declarations anything reaches, underlined at its `mod`: one deletion removes them all, so its declarations are not reported. `pub` is offered where the module around it `opens` to the unit's consumers.
pub fn unused_module(module: &Qualifier, at: Option<curios_core::Extent>, opens: bool) -> Lint {
    let way_out = match opens {
        true => "delete it or make it `pub`",
        false => "delete it",
    };

    Lint::unused(
        LintKind::UnusedDeclaration,
        at,
        "module",
        module.last(),
        way_out,
    )
}

/// Every declaration the procedure that proves a bound may write into a proof, which elaboration writes after the lowering and no declaration names ([`EntailmentSyntax::targets`](curios_surface::EntailmentSyntax::targets)): each a root wherever it stands.
pub fn prover_roots(syntax: &SyntaxRegistry) -> BTreeSet<curios_core::Global> {
    syntax
        .entailment
        .targets(
            syntax.equality,
            syntax.conjunction,
            syntax.eql,
            syntax.proof,
        )
        .map(|name| curios_core::Global::Authored(name.authored()))
        .collect()
}

/// Whether a `_` prefix on its own name keeps the declaration at `name` unused on purpose, which makes it a root, so what it reads is used. A module's name keeps nothing.
pub fn kept(name: &Authored) -> bool {
    name.label().starts_with('_')
}

/// Whether a definition is one the reader declared under its own name: a `def`, a `foreign`, or the type former of an `induct`, `struct` or `concept`. A constructor, a witness and a test are reached through their owner or are roots, and are never reported; a concept's method is its field, and no definition.
pub fn is_reportable(declared: curios_core::Declared) -> bool {
    declared.is_defined() || declared.is_former() || declared == curios_core::Declared::Foreign
}
