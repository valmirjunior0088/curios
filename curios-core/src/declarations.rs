//! The declarations a module's items make, as a walk asks for them: what elaboration finds a declaration by, from a name it is asked for, visiting none it is not asked for.
//!
//! **A declaration is one item, with every name it declares.** A family's constructors are names its item declares and none of its definitions holds ([`Item::declared_names`](crate::Item::declared_names)), so they are their family's declaration's with no item of their own. A declaration is therefore told by its item's place, and the declarations are the module's items.
//!
//! **Made where the module is made**, and kept with whatever holds the module, so a walk asking for one declaration reads its item and no other's. The table is persistent, so the declarations of a version of a module are its module's with those of what the version changed made again.

#[cfg(test)]
mod tests;

use {
    super::{Definitions, Global, Items, Shaped},
    curios_common::Persistent,
};

/// The declarations a module's items make. See the module documentation.
#[derive(Debug, Clone, Default)]
pub struct Declarations {
    /// For each name an item declares, the item's place, which is its declaration's.
    names: Persistent<Global, usize>,
}

impl Declarations {
    /// The declarations `definitions`' items make, each item's read off what its place declares: of a stored module, with nothing restored.
    pub fn of<T: Shaped>(definitions: &Definitions<T>) -> Self {
        let mut declarations = Self::default();
        for place in definitions.items.places() {
            declarations.place(&definitions.items, place);
        }

        declarations
    }

    /// These declarations, of a module's items, made those of `items`, a version of them: the items at the places `removed` names taken out, each with the names it declared, and those at `placed` put in, each read now. A place an item was replaced at is in both. Every declaration neither touches keeps its entries unread.
    pub fn revise<T: Shaped>(
        &mut self,
        items: &Items<T>,
        removed: &[(usize, Vec<Global>)],
        placed: &[usize],
    ) {
        for (_, names) in removed {
            for name in names {
                self.names.remove(name);
            }
        }
        for place in placed {
            self.place(items, *place);
        }
    }

    /// The declaration the item at `place` of `items` is, with every name it declares.
    fn place<T: Shaped>(&mut self, items: &Items<T>, place: usize) {
        for name in items.names(place) {
            self.names.insert(name, place);
        }
    }

    /// The declaration declaring `name`, by its item's place, where the module declares it.
    pub fn declaration(&self, name: &Global) -> Option<usize> {
        self.names.get(name).copied()
    }

    /// Every name the module declares, in no stated order.
    pub fn names(&self) -> impl Iterator<Item = &Global> {
        self.names.iter().map(|(name, _)| name)
    }
}
