//! The term lowering writes and elaboration reads: a node that is one of Core's shapes over lowered children or a transient, a form only lowering writes, under a handle of its own, so what lowering writes is no term of the trusted base. Every shape is Core's, walked by Core's walks ([`Traverse`]), and the handle is this crate's.
//!
//! **A handle as Core's term is.** A lowered term is an `Rc`-shared node with the derivations a node is asked for — the scalars Core's term keeps ([`Scalars`]) and the names it mentions — each filled on first demand, and an extent per occurrence, which identity ignores: hash and equality read the node alone. A transient's derivations are read off its children, as a shape's are.
//!
//! **Core enters by a walk that embeds it** ([`embed`]), where elaboration hands a term it built back to itself: a node more than one owner holds is embedded once, so a term that shares its nodes is embedded in its own size and not its tree's.

#[cfg(test)]
mod tests;

use {
    curios_common::recurse,
    curios_core::{
        Bound, Extent, Free, FuncType, Mention, Mentions, MetavarSpine, Method, Scalars, Shaped,
        Subterm, Term, Transient, Traverse, Var, Visitor,
    },
    std::{
        cell::OnceCell,
        collections::HashMap,
        fmt,
        hash::{DefaultHasher, Hash, Hasher},
        ops::Deref,
        rc::Rc,
    },
};

/// A lowered term: an `Rc`-shared [`Node`] with its derivations, and the extent of the occurrence. See the module documentation.
#[derive(Clone)]
pub struct Lowered {
    extent: Option<Extent>,
    inner: Rc<Shared>,
}

/// What a lowered term is: one of Core's shapes over lowered children, or a transient.
#[derive(Debug, PartialEq, Eq, Hash)]
pub enum Node {
    Core(Subterm<Lowered>),
    Transient(Transient<Lowered>),
}

/// A lowered node and its derivations, shared by every occurrence, each derivation filled once, on first demand, from its children's.
struct Shared {
    scalars: OnceCell<Scalars>,
    mentions: OnceCell<Mentions>,
    node: Node,
}

impl Lowered {
    /// Where this occurrence was written.
    pub fn extent(&self) -> Option<Extent> {
        self.extent
    }

    /// This term written at `extent`, where it holds no extent of its own.
    pub fn with_extent(mut self, extent: Extent) -> Self {
        if self.extent.is_none() {
            self.extent = Some(extent);
        }
        self
    }

    fn new(node: Node) -> Self {
        Self {
            extent: None,
            inner: Rc::new(Shared {
                scalars: OnceCell::new(),
                mentions: OnceCell::new(),
                node,
            }),
        }
    }

    /// The node `inner` holds, at this occurrence's extent.
    fn at(&self, inner: &Rc<Shared>) -> Self {
        Self {
            extent: self.extent,
            inner: Rc::clone(inner),
        }
    }

    fn scalars(&self) -> Scalars {
        *self.inner.scalars.get_or_init(|| {
            recurse(|| match &self.inner.node {
                Node::Core(subterm) => Scalars::of(subterm),
                Node::Transient(transient) => transient_scalars(transient),
            })
        })
    }
}

/// A transient's scalars, each read off its children as a shape's are: it holds no variable, metavariable, level or group of its own, and reaches past the binders above it as far as they do ([`Transient::reach`]).
fn transient_scalars(transient: &Transient<Lowered>) -> Scalars {
    let mut hasher = DefaultHasher::new();
    transient.hash(&mut hasher);
    let children = || transient.subterms();

    Scalars {
        reach: transient.reach(),
        newest_local: children().filter_map(Shaped::newest_local).max(),
        has_metavar: children().any(Bound::has_metavar),
        has_transient: true,
        has_universe_meta: children().any(Bound::has_universe_meta),
        has_universe_data: children().any(Shaped::has_universe_data),
        has_universes: children().any(Shaped::has_universes),
        has_group: children().any(Shaped::has_group),
        hash: hasher.finish(),
    }
}

/// One of Core's shapes as a lowered node; a transient it holds is the node's own ([`Node::Transient`]), as an embedding hands one over.
impl From<Subterm<Lowered>> for Lowered {
    fn from(subterm: Subterm<Lowered>) -> Self {
        match subterm {
            Subterm::Transient(transient) => Self::new(Node::Transient(transient)),
            subterm => Self::new(Node::Core(subterm)),
        }
    }
}

impl From<Transient<Lowered>> for Lowered {
    fn from(transient: Transient<Lowered>) -> Self {
        Self::new(Node::Transient(transient))
    }
}

impl Deref for Lowered {
    type Target = Node;

    fn deref(&self) -> &Node {
        &self.inner.node
    }
}

/// A lowered term prints as its node: its extent and caches are no part of what it is.
impl fmt::Debug for Lowered {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.inner.node.fmt(formatter)
    }
}

/// One node is one term, and two nodes of two hashes are two terms, each answered before the nodes are compared.
impl PartialEq for Lowered {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.inner, &other.inner)
            || (self.scalars().hash == other.scalars().hash
                && recurse(|| self.inner.node == other.inner.node))
    }
}

impl Eq for Lowered {}

impl Hash for Lowered {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_u64(self.scalars().hash);
    }
}

impl<U: Shaped> Traverse<Lowered, U> for Lowered {
    type Into = U;

    fn traverse<V: Visitor<Lowered, U>>(&self, visit: &mut V) -> U {
        visit.term(self)
    }
}

impl Bound<Lowered> for Lowered {
    fn any_term<P: FnMut(&Lowered) -> bool>(&self, pred: &mut P) -> bool {
        pred(self)
    }

    fn reach(&self) -> usize {
        self.scalars().reach
    }

    fn has_metavar(&self) -> bool {
        self.scalars().has_metavar
    }

    fn has_transient(&self) -> bool {
        self.scalars().has_transient
    }

    fn has_universe_meta(&self) -> bool {
        self.scalars().has_universe_meta
    }

    /// A shape's mentions are its children's and its own reference's; a transient's are its children's, and the declaration a written name or a method's concept names.
    fn mentions(&self) -> Mentions {
        self.inner
            .mentions
            .get_or_init(|| {
                recurse(|| match &self.inner.node {
                    Node::Core(subterm) => subterm.mentions(),
                    Node::Transient(Transient::Name(name))
                    | Node::Transient(Transient::Method(Method { concept: name, .. })) => {
                        Mentions::single(Mention::Declaration(*name))
                    }
                    Node::Transient(transient) => {
                        Mentions::union(transient.subterms().map(Bound::mentions))
                    }
                })
            })
            .clone()
    }
}

impl Shaped for Lowered {
    /// Nothing ranks a lowered term, so a spine of one keeps nothing of its entries' ranks.
    type SpineRank = ();

    fn rank_changed(_: &mut (), _: i64, _: &Lowered, _: bool) {}

    fn binder(binder: &Free) -> Self {
        Lowered::from(Subterm::Var(Var::free(*binder)))
    }

    fn newest_local(&self) -> Option<u64> {
        self.scalars().newest_local
    }

    fn hash_value(&self) -> u64 {
        self.scalars().hash
    }

    fn has_universe_data(&self) -> bool {
        self.scalars().has_universe_data
    }

    fn has_universes(&self) -> bool {
        self.scalars().has_universes
    }

    fn has_group(&self) -> bool {
        self.scalars().has_group
    }

    fn shifted<B: Bound<Lowered>>(value: &B, amount: usize) -> B {
        value.traverse(&mut Rebind::new(None, |depth, var| {
            var.as_bound()
                .filter(|&index| index >= depth)
                .map(|index| Lowered::from(Subterm::Var(Var::bound(index + amount))))
        }))
    }

    fn captured<B: Bound<Lowered>>(
        value: &B,
        count: usize,
        oldest: u64,
        place: impl Fn(&Free) -> Option<usize>,
    ) -> B {
        value.traverse(&mut Rebind::new(Some(oldest), |depth, var| {
            var.as_free()
                .and_then(&place)
                .map(|index| Var::bound(depth + index))
                .or_else(|| {
                    var.as_bound()
                        .filter(|&index| index >= depth)
                        .map(|index| Var::bound(index + count))
                })
                .map(|var| Lowered::from(Subterm::Var(var)))
        }))
    }

    fn instantiated<B: Bound<Lowered>>(
        value: &B,
        count: usize,
        mut term: impl FnMut(usize) -> Self,
    ) -> B {
        value.traverse(&mut Rebind::new(None, |depth, var| {
            var.as_bound().and_then(|index| {
                index.checked_sub(depth).map(|delta| match delta < count {
                    true => term(delta).shift(depth),
                    false => Lowered::from(Subterm::Var(Var::bound(index - count))),
                })
            })
        }))
    }

    fn shape(&self) -> Option<&Subterm<Lowered>> {
        match &self.inner.node {
            Node::Core(subterm) => Some(subterm),
            Node::Transient(_) => None,
        }
    }

    fn ends_in_sort(&self) -> bool {
        let mut result = self;
        while let Node::Core(Subterm::FuncType(FuncType { telescope })) = &**result {
            result = telescope.terminal();
        }
        matches!(
            &**result,
            Node::Core(Subterm::Sort(_)) | Node::Transient(Transient::Sort(_))
        )
    }
}

/// A walk of a lowered term that replaces its variables, standing at the depth of the binders it has entered: what shifting, capturing and instantiating are. A variable is replaced at its node, by a lowered term of any form, the occurrence keeping its extent. A subterm the walk cannot change is handed back whole — one whose reach its depth covers, holding no local as new as the oldest binder a capture binds — and a node it rebuilt at one depth is rebuilt there once, since a replacement is a function of the variable and the depth alone.
struct Rebind<F> {
    depth: usize,
    /// The oldest binder a capture binds, a local no older than which it replaces.
    oldest: Option<u64>,
    var: F,
    /// Each node rebuilt, by its address and the depth it was rebuilt at, held beside its rebuild so the address names it for as long as the walk does.
    rebuilt: HashMap<(usize, usize), (Lowered, Lowered)>,
}

impl<F: FnMut(usize, &Var) -> Option<Lowered>> Rebind<F> {
    fn new(oldest: Option<u64>, var: F) -> Self {
        Self {
            depth: 0,
            oldest,
            var,
            rebuilt: HashMap::new(),
        }
    }

    /// Whether the walk changes nothing in `term`: nothing it reaches is a loose index the depth leaves open, and no local in it is one a capture binds.
    fn passes_over(&self, term: &Lowered) -> bool {
        term.reach() <= self.depth
            && self
                .oldest
                .is_none_or(|oldest| term.newest_local().is_none_or(|newest| newest < oldest))
    }
}

impl<F> Visitor<Lowered> for Rebind<F>
where
    F: FnMut(usize, &Var) -> Option<Lowered>,
{
    fn term(&mut self, term: &Lowered) -> Lowered {
        if self.passes_over(term) {
            return term.clone();
        }
        if let Node::Core(Subterm::Var(var)) = &**term {
            return match (self.var)(self.depth, var) {
                Some(replaced) => term.at(&replaced.inner),
                None => term.clone(),
            };
        }
        let key = (Rc::as_ptr(&term.inner) as usize, self.depth);
        if let Some((_, rebuilt)) = self.rebuilt.get(&key) {
            return term.at(&rebuilt.inner);
        }
        let rebuilt = recurse(|| match &term.inner.node {
            Node::Core(subterm) => Lowered::from(subterm.traverse(self)),
            Node::Transient(transient) => Lowered::from(transient.traverse(self)),
        });
        let rebuilt = term.at(&rebuilt.inner);
        self.rebuilt.insert(key, (term.clone(), rebuilt.clone()));
        rebuilt
    }

    /// Every variable is a node [`Visitor::term`] replaces before its shape is walked.
    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    fn spine(&mut self, spine: &MetavarSpine<Lowered>) -> MetavarSpine<Lowered> {
        spine.walked(|entry| self.term(entry))
    }

    fn enter_scope(&mut self, amount: usize) {
        self.depth += amount;
    }

    fn leave_scope(&mut self, amount: usize) {
        self.depth -= amount;
    }
}

/// `term`, a term elaboration built, as a lowered one: each of Core's shapes over its children embedded, and each node more than one owner holds embedded once, so the embedding shares as the term does.
pub fn embed(term: &Term) -> Lowered {
    Embed::default().term(term)
}

/// The walk [`embed`] is: each node embedded once, by its identity, held beside its embedding so the identity names it for as long as the walk does.
#[derive(Default)]
struct Embed {
    embedded: HashMap<usize, (Term, Lowered)>,
}

impl Visitor<Term, Lowered> for Embed {
    fn term(&mut self, term: &Term) -> Lowered {
        let embedded = match self.embedded.get(&term.identity()) {
            Some((_, embedded)) => embedded.clone(),
            None => {
                let embedded = Lowered::from(recurse(|| (**term).traverse(self)));
                self.embedded
                    .insert(term.identity(), (term.clone(), embedded.clone()));
                embedded
            }
        };
        Lowered {
            extent: term.extent(),
            inner: embedded.inner,
        }
    }

    /// A variable is embedded as it stands.
    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine<Lowered> {
        spine.walked(|entry| self.term(entry))
    }

    /// An embedding replaces no variable, so the depth it stands at changes nothing.
    fn enter_scope(&mut self, _: usize) {}

    fn leave_scope(&mut self, _: usize) {}
}
