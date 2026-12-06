//! Where an attempt mints what its declaration's lowering left open: each hole and goal a metavariable of its own, and each written sort a level, with a quality where it is a `Sort`.
//!
//! **Lowering numbers, the attempt mints.** Lowering writes a hole, a goal or a sort as a transient under a key its declaration numbers from zero ([`Transient::Hole`], [`Transient::Goal`], [`Transient::Sort`]), and the attempt mints one identity for each key in its own state, in key order: a key written twice — a parameter's annotation lowered again under its lambda — is one metavariable or one level wherever it stands, and an attempt made again mints the same identities. Nothing lowering hands over names an identity of the elaborator's, so no counter of the attempt starts above one of lowering's.

use {
    super::Context,
    curios_core::{
        Build, Entrypoint, Extent, Item, Level, MetavarId, SortForm, UniverseConstraintOrigin,
    },
    curios_surface::{HoleKey, Lowered, LoweredSort, Node, Rewrite, SortKey, Transient},
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
    },
};

/// What an attempt's items leave open, by key: each hole or goal, and each sort with what was written of it.
#[derive(Default)]
struct Open {
    holes: BTreeSet<HoleKey>,
    sorts: BTreeMap<SortKey, (LoweredSort, Option<Extent>)>,
}

/// The identity the attempt minted for each key.
#[derive(Default)]
struct Minted {
    holes: BTreeMap<HoleKey, MetavarId>,
    sorts: BTreeMap<SortKey, Lowered>,
}

impl Context<'_> {
    /// `items`, the declaration under way's, with what their lowering left open minted in the attempt just begun ([`Context::attempt`]).
    pub(crate) fn open_items<'i>(
        &mut self,
        items: impl IntoIterator<Item = &'i Item<Lowered>>,
    ) -> Vec<Item<Lowered>> {
        let items = items.into_iter().collect::<Vec<_>>();
        let open = Rc::new(RefCell::new(Open::default()));
        let mut visit = collecting(Rc::clone(&open));
        for item in &items {
            item.traverse(&mut visit);
        }

        let mut visit = self.opening(&open.borrow());
        items.iter().map(|item| item.traverse(&mut visit)).collect()
    }

    /// The entry, with what its lowering left open minted in the attempt just begun, as [`Context::open_items`] opens a declaration's items.
    pub(crate) fn open_entry(&mut self, entry: &Entrypoint<Lowered>) -> Entrypoint<Lowered> {
        let open = Rc::new(RefCell::new(Open::default()));
        entry.traverse(&mut collecting(Rc::clone(&open)));
        entry.traverse(&mut self.opening(&open.borrow()))
    }

    /// The visit that replaces each key `open` holds by the identity minted for it here, in key order.
    fn opening(&mut self, open: &Open) -> Rewrite<impl FnMut(&Lowered) -> Option<Lowered> + use<>> {
        let mut minted = Minted::default();
        for key in &open.holes {
            minted.holes.insert(*key, self.mint_metavar());
        }
        let solver = &mut self.underway.attempt.universe_solver;
        // In key order, which is the order the sorts were written in: a written `Sort`'s quality is a parameter of its declaration where nothing decides it, and parameters are generalized in the order they were written.
        for (key, (sort, extent)) in &open.sorts {
            let origin = sort
                .written_sort(*extent)
                .map(UniverseConstraintOrigin::Written);
            let level = Level::meta(solver.fresh(sort.role, origin));
            let term = match sort.form {
                SortForm::Type => Lowered::type_at(level),
                SortForm::Prop => Lowered::prop_at(level),
                SortForm::Sort => {
                    Lowered::sort_at(solver.written_quality(sort.written_sort(*extent)), level)
                }
            };
            minted.sorts.insert(*key, term);
        }

        // Each stands at the extent of the occurrence it replaces, as the walk places it.
        Rewrite::new(move |term: &Lowered| {
            if !term.has_transient() {
                return Some(term.clone());
            }
            match &**term {
                Node::Transient(Transient::Hole(key)) => Some(Lowered::hole(minted.holes[key])),
                Node::Transient(Transient::Goal(key)) => Some(Lowered::goal(minted.holes[key])),
                Node::Transient(Transient::Sort(sort)) => Some(minted.sorts[&sort.key].clone()),
                _ => None,
            }
        })
    }
}

/// The visit that notes in `open` each key a term holds, and leaves the term as it is.
fn collecting(open: Rc<RefCell<Open>>) -> Rewrite<impl FnMut(&Lowered) -> Option<Lowered>> {
    Rewrite::new(move |term: &Lowered| {
        if !term.has_transient() {
            return Some(term.clone());
        }
        let mut open = open.borrow_mut();
        match &**term {
            Node::Transient(Transient::Hole(key) | Transient::Goal(key)) => {
                open.holes.insert(*key);
            }
            // Every node of one key stands at the one place its text was written, so the first met says where.
            Node::Transient(Transient::Sort(sort)) => {
                open.sorts
                    .entry(sort.key)
                    .or_insert_with(|| (sort.clone(), term.extent()));
            }
            _ => return None,
        }
        Some(term.clone())
    })
}
