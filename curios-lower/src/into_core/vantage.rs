//! A finished unit seen as resolution saw it: what a reader of the unit asks of its names after the lowering is done, each answered by the rule the lowering resolved a name by, over the tables it stored.

use super::*;

/// A unit over the units it was lowered over. It answers what a module exposes, what a path names and what a name is declared as, and hands out no table.
pub struct Vantage<'a> {
    /// The units, in dependency order, the one the questions are asked of last.
    units: Vec<&'a PreparedText>,
    // The unit's own tables as the nearest base, where the lowering held them as the layer it wrote: every read answers alike, since mount sets are disjoint.
    table: Scoped<'a, ModuleInfo>,
    public: Scoped<'a, PublicInterface>,
}

impl<'a> Vantage<'a> {
    /// `unit` over `predecessors`, the units it was lowered over, in that order.
    pub fn of(unit: &'a PreparedText, predecessors: &[&'a PreparedText]) -> Self {
        let units = predecessors
            .iter()
            .copied()
            .chain([unit])
            .collect::<Vec<_>>();

        Self {
            table: Scoped::over(units.iter().map(|unit| &unit.table).collect()),
            public: Scoped::over(units.iter().map(|unit| &unit.public).collect()),
            units,
        }
    }

    /// What `module` exposes: each name its export view holds, with what the name stands for. `None` for a path that names no module.
    pub fn interface(&self, module: &Qualifier) -> Option<&PublicInterface> {
        self.public.get(module)
    }

    /// What every module in scope exposes.
    pub fn interfaces(&self) -> impl Iterator<Item = (&Qualifier, &PublicInterface)> {
        self.public.iter()
    }

    /// Whether every `mod` line from `root` down to `module`, a module within it, is written `pub`: whether whoever may name `root` reaches the module.
    pub fn reached(&self, root: &Qualifier, module: &Qualifier) -> bool {
        reached_from(root, module, |module| self.table.get(module))
    }

    /// The declaration `segments` name from the module `start`, for a reader in the module `consumer`: the walk a written path takes. `None` where a step is absent or out of the reader's view.
    pub fn named(
        &self,
        consumer: &Qualifier,
        start: Qualifier,
        segments: &[&str],
    ) -> Option<Authored> {
        visible_path(&self.public, &self.table, consumer, start, segments)
    }

    /// What `name` is declared as, by whichever unit in scope declares it, with nothing read ([`PreparedText::declared_as`]).
    pub fn declared_as(&self, name: &curios_core::Global) -> Option<curios_core::Declared> {
        self.units.iter().find_map(|unit| unit.declared_as(name))
    }

    /// Why the absolute `path` names nothing for a reader at the root ([`PreparedText::unnamed_by`]).
    pub(crate) fn unnamed(&self, path: &Qualifier) -> Option<curios_core::Unresolved> {
        let segments = path.iter().collect::<Vec<_>>();
        let (last, parents) = segments.split_last()?;
        let root = Qualifier::empty();
        let mounts = self
            .units
            .iter()
            .flat_map(|unit| &unit.mounts)
            .cloned()
            .collect::<Vec<_>>();
        let own = self.units.last().expect("the unit itself is the last");
        let reach = Reach::over(&mounts, &own.visible);
        let refused = |parent: &Qualifier, label: &str, sought| {
            unresolved(
                &self.public,
                &self.table,
                reach,
                &root,
                parent,
                label,
                sought,
            )
        };

        let mut current = root;
        for segment in parents {
            match visible(&self.public, &self.table, &root, &current, segment) {
                Some(child) => current = child,
                None => return Some(refused(&current, segment, curios_core::Sought::Module)),
            }
        }
        // The last step names a declaration or a module, which a question takes either of.
        let binding = visible::<Authored>(&self.public, &self.table, &root, &current, last);
        let module = visible::<Qualifier>(&self.public, &self.table, &root, &current, last);

        (binding.is_none() && module.is_none())
            .then(|| refused(&current, last, curios_core::Sought::Either))
    }
}
