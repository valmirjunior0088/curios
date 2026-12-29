//! What a label leads to. A module holds labels in two namespaces beside each other, its child modules and its bindings, and a step of a path, an export and an import each read one of them: [`Target`] is what reading either has in common, so the rule is written once and what it answers stays in the answer's type.

use {super::*, std::hash::Hash};

/// What a label of a module leads to in one of its two namespaces: a module, by its path ([`Qualifier`]), or a binding, by its name ([`Authored`]).
pub trait Target: Copy + Ord + Hash {
    /// How a module declares a label of this namespace.
    type Declares: Copy + PartialEq;

    /// What a name of this namespace is sought as.
    const SOUGHT: curios_core::Sought;

    /// What `module` holds under `label` where it declares it itself.
    fn below(module: &Qualifier, label: &str) -> Self;

    /// What a module exports of this namespace, by label.
    fn exports(public: &PublicInterface) -> &BTreeMap<String, Self>;
    fn exports_mut(public: &mut PublicInterface) -> &mut BTreeMap<String, Self>;

    /// How a module declares `label` in this namespace.
    fn declares(info: &ModuleInfo, label: &str) -> Option<Self::Declares>;

    /// Every label a module declares in this namespace.
    fn labels(info: &ModuleInfo) -> impl Iterator<Item = &str>;

    /// Whether what was read of the units in scope declares this, a module one a unit is mounted at among them, which no line declares: a name nothing declares is one an item the parser could not read may have ([`Held::supposed`]).
    fn is_declared(&self, table: &Scoped<'_, ModuleInfo>) -> bool;

    /// The read of the label this extends its module by, off that module's table and interface.
    fn in_module(self) -> Consulted;

    /// The read of the label this extends a module body by, off that body's lexical scope.
    fn in_scope(self) -> Consulted;

    /// What a module body's lexical scope holds of this namespace.
    fn scope<'c>(context: &'c Context<'_>) -> &'c Labels<Self>;
    fn scope_mut<'c>(context: &'c mut Context<'_>) -> &'c mut Labels<Self>;

    /// The refusal of `label`, claimed twice in one scope and `first` where it was claimed first.
    fn claimed_twice(label: String, first: Option<Span>) -> Error;

    /// What a `use` that brings this into scope as `label` is recorded as.
    fn imported(self, label: &str) -> Import;
}

impl Target for Qualifier {
    type Declares = ChildInfo;

    const SOUGHT: curios_core::Sought = curios_core::Sought::Module;

    fn below(module: &Qualifier, label: &str) -> Self {
        module.with(label)
    }

    fn exports(public: &PublicInterface) -> &BTreeMap<String, Self> {
        &public.children
    }

    fn exports_mut(public: &mut PublicInterface) -> &mut BTreeMap<String, Self> {
        &mut public.children
    }

    fn declares(info: &ModuleInfo, label: &str) -> Option<ChildInfo> {
        info.child(label)
    }

    fn labels(info: &ModuleInfo) -> impl Iterator<Item = &str> {
        info.children().map(|(label, _)| label)
    }

    fn is_declared(&self, table: &Scoped<'_, ModuleInfo>) -> bool {
        table.get(self).is_some()
            || !self.is_root()
                && table
                    .get(&self.without_last())
                    .is_some_and(|info| info.child(self.last()).is_some())
    }

    fn in_module(self) -> Consulted {
        Consulted::Child(self)
    }

    fn in_scope(self) -> Consulted {
        Consulted::ScopedModule(self)
    }

    fn scope<'c>(context: &'c Context<'_>) -> &'c Labels<Self> {
        &context.modules
    }

    fn scope_mut<'c>(context: &'c mut Context<'_>) -> &'c mut Labels<Self> {
        &mut context.modules
    }

    fn claimed_twice(label: String, first: Option<Span>) -> Error {
        Error::QualifierConflict {
            qualifier: label,
            first,
        }
    }

    fn imported(self, label: &str) -> Import {
        Import::Module {
            module: self,
            label: label.to_string(),
        }
    }
}

impl Target for Authored {
    type Declares = bool;

    const SOUGHT: curios_core::Sought = curios_core::Sought::Binding;

    fn below(module: &Qualifier, label: &str) -> Self {
        module.declaring(label)
    }

    fn exports(public: &PublicInterface) -> &BTreeMap<String, Self> {
        &public.bindings
    }

    fn exports_mut(public: &mut PublicInterface) -> &mut BTreeMap<String, Self> {
        &mut public.bindings
    }

    fn declares(info: &ModuleInfo, label: &str) -> Option<bool> {
        info.get_binding(label)
    }

    fn labels(info: &ModuleInfo) -> impl Iterator<Item = &str> {
        info.bindings().map(|(label, _)| label)
    }

    fn is_declared(&self, table: &Scoped<'_, ModuleInfo>) -> bool {
        table
            .get(&self.scope())
            .is_some_and(|info| info.get_binding(self.label()).is_some())
    }

    fn in_module(self) -> Consulted {
        Consulted::Binding(self)
    }

    fn in_scope(self) -> Consulted {
        Consulted::ScopedBinding(self)
    }

    fn scope<'c>(context: &'c Context<'_>) -> &'c Labels<Self> {
        &context.bindings
    }

    fn scope_mut<'c>(context: &'c mut Context<'_>) -> &'c mut Labels<Self> {
        &mut context.bindings
    }

    fn claimed_twice(label: String, first: Option<Span>) -> Error {
        Error::BindingConflict { label, first }
    }

    fn imported(self, label: &str) -> Import {
        Import::Binding {
            global: curios_core::Global::Authored(self),
            spelling: label.to_string(),
        }
    }
}

/// What a module body's lexical scope holds in one namespace, by label.
pub struct Labels<T> {
    pub held: HashMap<String, T>,
    /// The `use` site each imported label came through, which a reference resolving through the label marks used. A declaration of the body enters without one.
    pub sites: HashMap<String, usize>,
    /// Where each label was claimed, for the claims a place was written for: what a second claim of the label is shown.
    pub claims: HashMap<String, Span>,
}

impl<T> Labels<T> {
    pub fn new() -> Self {
        Self {
            held: HashMap::new(),
            sites: HashMap::new(),
            claims: HashMap::new(),
        }
    }
}
