//! Auditing what a module's public interface exposes: that no public declaration's type reaches a private name, and that no re-export widens an item's audience past what its own module granted.
//!
//! The two walks share one question — who may see this referent? — asked at two seams. [`audit_dependencies`] asks it of every name a public declaration's type mentions; [`audit_public_exposures`] asks it of every name a module re-exports. Both resolve a referent through the alias chain first, so a public alias to a private nominal is caught where it is written rather than where it is used.

use {
    super::{
        AliasEdge, Aliases, AudienceScope, Audiences, Declared, Entry, PreparedText,
        PublicInterface, Scoped, globals,
    },
    crate::Error,
    curios_common::{Plicity, Qualifier, Span},
    curios_core::Bound,
    curios_surface::Lowered,
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet, HashSet},
};

/// Follow a directly attached representation provenance or a chain of bare, transparent type aliases to the underlying nominal registry entry.
fn exposed_nominal<'a>(
    entry: &Entry,
    aliases: &'a Aliases,
    scope: NominalScope<'_>,
) -> Option<(curios_core::Global, Vec<&'a AliasEdge>)> {
    let mut current =
        curios_core::Global::Authored(*entry.representation.as_ref().unwrap_or(&entry.target));
    let mut seen = HashSet::new();
    let mut traversed = Vec::new();

    loop {
        if scope.declares(&current) {
            return Some((current, traversed));
        }
        if !seen.insert(current) {
            return None;
        }
        let edge = aliases.edge(&current)?;
        current = edge.target;
        traversed.push(edge);
    }
}

/// Every nominal declaration an alias chain can land on: the unit's own, over the ones its predecessors already made visible.
///
/// A *scope*, not a merged map. The audit walks alias edges until it reaches something nominal, and an alias may legitimately point at a type from an earlier unit — so the question crosses the boundary and is answered by asking every half. Merging them upstream would answer it too, with a map whose correctness here depended on somebody else having concatenated the prelude into it and nothing saying so. See `documentation/design/compilation/a-unit-holds-its-own-definitions-and-the-prelude-is-an-environment.md`.
#[derive(Clone, Copy)]
pub struct NominalScope<'a> {
    /// The units already lowered, in dependency order. Empty when this lowering *is* the first and there is nothing beneath it.
    predecessors: &'a [&'a PreparedText],
    induct_decls: &'a BTreeMap<curios_core::Global, curios_core::InductDecl<Lowered>>,
    struct_decls: &'a BTreeMap<curios_core::Global, curios_core::StructDecl<Lowered>>,
    concepts: &'a BTreeMap<curios_core::Global, curios_core::ConceptDecl>,
    /// Over a baseline, the baseline with every name it declared the unit no longer holds as it did: what holds the entry of a declaration the walk did not lower.
    kept: Option<(&'a PreparedText, &'a HashSet<curios_core::Global>)>,
}

impl<'a> NominalScope<'a> {
    pub fn new(
        predecessors: &'a [&'a PreparedText],
        induct_decls: &'a BTreeMap<curios_core::Global, curios_core::InductDecl<Lowered>>,
        struct_decls: &'a BTreeMap<curios_core::Global, curios_core::StructDecl<Lowered>>,
        concepts: &'a BTreeMap<curios_core::Global, curios_core::ConceptDecl>,
        kept: Option<(&'a PreparedText, &'a HashSet<curios_core::Global>)>,
    ) -> Self {
        Self {
            predecessors,
            induct_decls,
            struct_decls,
            concepts,
            kept,
        }
    }

    /// The entry the unit holds for `name` where the walk did not lower its declaration: the baseline's.
    fn kept(&self, name: &curios_core::Global) -> Option<&'a curios_core::Nominal<Lowered>> {
        let (baseline, gone) = self.kept?;

        (!gone.contains(name))
            .then(|| baseline.nominal(name))
            .flatten()
    }

    /// Whether `name` names an `induct` or a `struct` anywhere in scope.
    fn declares(&self, name: &curios_core::Global) -> bool {
        self.induct(name).is_some() || self.struct_(name).is_some()
    }

    fn induct(&self, name: &curios_core::Global) -> Option<&'a curios_core::InductDecl<Lowered>> {
        self.induct_decls
            .get(name)
            .or_else(|| self.kept(name)?.inductive())
            .or_else(|| {
                self.predecessors
                    .iter()
                    .rev()
                    .find_map(|base| base.nominal(name)?.inductive())
            })
    }

    fn struct_(&self, name: &curios_core::Global) -> Option<&'a curios_core::StructDecl<Lowered>> {
        self.struct_decls
            .get(name)
            .or_else(|| self.kept(name)?.record())
            .or_else(|| {
                self.predecessors
                    .iter()
                    .rev()
                    .find_map(|base| base.nominal(name)?.record())
            })
    }

    /// Whether the record `name` names is a concept's, asked where [`NominalScope::struct_`] answers its record.
    fn is_concept(&self, name: &curios_core::Global) -> bool {
        if self.struct_decls.contains_key(name) {
            return self.concepts.contains_key(name);
        }

        self.kept(name)
            .or_else(|| {
                self.predecessors
                    .iter()
                    .rev()
                    .find_map(|base| base.nominal(name))
            })
            .is_some_and(|nominal| nominal.concept().is_some())
    }
}

/// Everyone who can see `referent`, whether by its own name, through a transparent alias that stands for it, or, for a name under an internal root, through an export that shows it ([`AudienceScope::seen`]) — beside the paths of those exports.
fn referent_audience(
    audiences: AudienceScope<'_>,
    aliases: &Aliases,
    item: &Qualifier,
    referent: &curios_core::Global,
) -> (Vec<Qualifier>, Vec<Qualifier>) {
    let Some(qualifier) = referent.qualifier() else {
        return (Vec::new(), Vec::new());
    };
    let (mut audience, relays) = audiences.seen(qualifier, item);

    // A hop is matched by identity, and its qualifier is read off the name rather than split back out of a rendering.
    for alias in aliases.reaching(referent) {
        let Some(qualifier) = alias.qualifier() else {
            continue;
        };
        audience.extend(audiences.binding(qualifier));
    }

    (audience, relays)
}

/// A name some reader of an item cannot see, with the subtrees whose modules can, and the paths of the exports through which a name under an internal root is seen.
pub struct Unseen {
    referent: curios_core::Global,
    reach: Vec<Qualifier>,
    relays: Vec<Qualifier>,
}

impl Unseen {
    /// The name the readers do not see.
    pub fn referent(&self) -> &curios_core::Global {
        &self.referent
    }

    /// The module that keeps the name from the readers it does not reach: the one on the name's own path that stands directly under the widest subtree it reaches, where that module is written without `pub`. `child` answers whether a module declares a child of a label, and whether it wrote `pub` on it.
    ///
    /// `None` where what stands there is the name itself, a declaration written without `pub`, and where the reach stops for a reason its own path does not show, an export elsewhere. A name under an internal root is kept by the module its export stands in, read off the export's path instead.
    ///
    /// **The widest subtree, not the innermost private module.** A name declared in one private module and exported out of it into another reaches the second one's audience: writing `pub` on the first changes nothing, and it is the second that a reader is told of.
    pub fn behind(&self, child: &dyn Fn(&Qualifier, &str) -> Option<bool>) -> Option<Qualifier> {
        self.referent
            .qualifier()
            .into_iter()
            .chain(&self.relays)
            .find_map(|path| self.behind_path(path, child))
    }

    fn behind_path(
        &self,
        path: &Qualifier,
        child: &dyn Fn(&Qualifier, &str) -> Option<bool>,
    ) -> Option<Qualifier> {
        let widest = self
            .reach
            .iter()
            .filter(|root| path.is_within(root) && path != *root)
            .min_by_key(|root| root.segments().len())?;
        let below = &path.segments()[widest.segments().len()..];
        let [label, _, ..] = below else {
            return None;
        };

        (child(widest, label) == Some(false)).then(|| widest.with(label))
    }
}

/// Every consumer of `item`, exposed to `exposure`, must be able to see everything the item's signature names, its `dependencies`: the first that one of them cannot see is handed back. Checked against audiences rather than the declaration path, so an item re-exported out of a private module counts as visible exactly where the re-export puts it.
fn audit_dependencies(
    audiences: AudienceScope<'_>,
    aliases: &Aliases,
    exposure: &[Qualifier],
    item: &Qualifier,
    dependencies: impl IntoIterator<Item = curios_core::Global>,
) -> Result<(), Unseen> {
    for referent in dependencies {
        let (reach, relays) = referent_audience(audiences, aliases, item, &referent);
        if !Audiences::covers(exposure, &reach) {
            return Err(Unseen {
                referent,
                reach,
                relays,
            });
        }
    }

    Ok(())
}

/// How an audit places a refusal and makes it ([`audit_public_exposures`]): `placed` gives the span an extent of one of the unit's declarations lies on, and `named` the span a definition's name was written at. `refused` makes the refusal of the item whose path it is handed, for the name one of its readers cannot see: it holds the tables that say how a reader standing at the item writes each, and which declaration keeps the name from the rest.
pub struct Placing<'p> {
    pub placed: &'p dyn Fn(&curios_core::Extent) -> Option<Span>,
    pub named: &'p dyn Fn(&curios_core::Global) -> Option<Span>,
    pub refused: &'p dyn Fn(&Qualifier, &Unseen) -> Error,
}

/// Audit every declared signature and every exposed representation against the audience of the item carrying it. This runs after lowering because registry telescopes contain the complete signatures and transparent aliases have become canonical free-variable references. Re-export entries retain their representation provenance through the fixed point, so no `pub use` can upgrade an opaque declaration.
///
/// The declared type of every definition is audited here rather than during lowering: only the converged interface graph knows where a name ends up visible, so a signature naming an item re-exported out of a private child is accepted, while one naming something its own consumers cannot reach is not.
///
/// A refusal is placed at the name of the item that exposes: the declaration's own, or, for a binding a module re-exports, the declaration it stands for where this unit wrote it, as `placing` places and makes it ([`Placing`]).
///
/// **The definitions audited are `definitions`, each by its name in the order the unit's items stand, and the re-exports every one the unit makes or only those `reexports` names.** Over a baseline, these are what an edit could have made fail: every other one passed where the baseline was lowered and reads nothing that moved, so the first refusal a whole audit would find is the first of these. A definition not written under its own name is audited through nothing, its signature taken of none.
pub fn audit_public_exposures(
    public: &Scoped<'_, PublicInterface>,
    audiences: AudienceScope<'_>,
    definitions: &[(curios_core::Global, &Declared)],
    aliases: &Aliases,
    scope: NominalScope<'_>,
    placing: Placing<'_>,
    reexports: Option<&BTreeSet<(Qualifier, String)>>,
) -> Result<(), Error> {
    profile!("audit_public_exposures");
    let Placing {
        placed,
        named,
        refused,
    } = placing;
    let at = |error: Error, place: Option<Span>| match place {
        Some(span) => error.at(span),
        None => error,
    };

    for (name, declared) in definitions {
        // A witness has no authored path: "who can see this by its name" is not a question an anonymous declaration has. Its reach is the coherence check's.
        let Some(path) = name.qualifier() else {
            continue;
        };
        if declared.signature.is_empty() {
            continue;
        }

        let exposure = audiences.binding(path);
        let item = *path;
        audit_dependencies(
            audiences,
            aliases,
            &exposure,
            &item,
            declared.signature.iter().copied(),
        )
        .map_err(|unseen| {
            at(
                refused(path, &unseen),
                declared.label.as_ref().and_then(placed),
            )
        })?;
    }

    // By module and by label, so the exposure reported is the first the names give.
    let mut modules = match reexports {
        Some(reexports) => reexports
            .iter()
            .map(|(module, _)| module)
            .collect::<BTreeSet<_>>()
            .into_iter()
            .filter_map(|module| Some((module, public.own().get(module)?)))
            .collect::<Vec<_>>(),
        None => public.own().iter().collect::<Vec<_>>(),
    };
    modules.sort_by(|left, right| left.0.cmp(right.0));
    for (module, interface) in modules {
        let mut bindings = interface.bindings.iter().collect::<Vec<_>>();
        bindings.sort_by(|left, right| left.0.cmp(right.0));
        for (label, entry) in bindings {
            if reexports.is_some_and(|reexports| !reexports.contains(&(*module, label.clone()))) {
                continue;
            }
            let Some((nominal, traversed)) = exposed_nominal(entry, aliases, scope) else {
                continue;
            };
            let item = module.with(label);
            let exposure = audiences.module(module);
            let exposed = |unseen: Unseen| {
                at(
                    refused(&item, &unseen),
                    named(&curios_core::Global::Authored(item))
                        .or_else(|| named(&curios_core::Global::Authored(entry.target))),
                )
            };

            for alias in traversed {
                if let Some(dependencies) = &alias.dependencies {
                    audit_dependencies(
                        audiences,
                        aliases,
                        &exposure,
                        &item,
                        dependencies.iter().copied(),
                    )
                    .map_err(exposed)?;
                }
            }

            if let Some(induct_decl) = scope.induct(&nominal) {
                let nominal_dependencies = globals(&induct_decl.arity().mentions());
                audit_dependencies(audiences, aliases, &exposure, &item, nominal_dependencies)
                    .map_err(exposed)?;

                if induct_decl.rep_public() {
                    audit_dependencies(
                        audiences,
                        aliases,
                        &exposure,
                        &item,
                        induct_decl
                            .constructors()
                            .iter()
                            .flat_map(|(_, case)| globals(&case.payload().mentions())),
                    )
                    .map_err(exposed)?;
                }
            } else if let Some(struct_decl) = scope.struct_(&nominal) {
                // The parameter domains alone: `arity.mentions()` would reach the fields it terminates in, and the two are audited under different rules — parameters belong to the nominal type's public face, fields to its representation.
                let mut walk = &struct_decl.arity;
                let mut param_dependencies = Vec::new();
                while let curios_core::Telescope::Cons(_, domain, rest, ..) = walk {
                    param_dependencies.extend(globals(&domain.mentions()));
                    walk = rest.body();
                }
                audit_dependencies(audiences, aliases, &exposure, &item, param_dependencies)
                    .map_err(exposed)?;

                if struct_decl.rep_public {
                    audit_dependencies(
                        audiences,
                        aliases,
                        &exposure,
                        &item,
                        globals(&struct_decl.fields().mentions()),
                    )
                    .map_err(exposed)?;
                } else if scope.is_concept(&nominal) {
                    // A sealed concept's methods are called by their paths everywhere, so they are its interface; its superclasses are obligations resolution discharges, and are not.
                    let mut walk = struct_decl.fields();
                    let mut method_dependencies = Vec::new();
                    while let curios_core::Telescope::Cons(mark, domain, rest, ..) = walk {
                        if *mark != Plicity::Witness {
                            method_dependencies.extend(globals(&domain.mentions()));
                        }
                        walk = rest.body();
                    }
                    audit_dependencies(audiences, aliases, &exposure, &item, method_dependencies)
                        .map_err(exposed)?;
                }
            }
        }
    }

    Ok(())
}
