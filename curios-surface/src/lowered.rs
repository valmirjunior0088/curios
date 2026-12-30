//! The term lowering writes and elaboration reads: a node that is one of Core's shapes over lowered children or a transient, a form only lowering writes, under a handle of its own, so what lowering writes is no term of the trusted base. Every shape is Core's, walked by Core's walks ([`Traverse`]), and the handle is this crate's.
//!
//! **A handle as Core's term is.** A lowered term is an `Rc`-shared node with the derivations a node is asked for — the scalars Core's term keeps ([`Scalars`]) and the names it mentions — each filled on first demand, and an extent per occurrence, which identity ignores: hash and equality read the node alone. A transient's derivations are read off its children, as a shape's are. Every read of a node but its printing is a look of Core's count ([`curios_core::looks`]), as a read of Core's term's is, so what lowering and elaboration look at in what lowering writes is counted with the rest.
//!
//! **Core enters by a walk that embeds it** ([`embed`]), where elaboration hands a term it built back to itself: a node more than one owner holds is embedded once, so a term that shares its nodes is embedded in its own size and not its tree's. An embedded node keeps the term it embeds, and read back ([`Lowered::core`]) it is that term and no copy of it: what elaboration embeds and reads again shares what it shared. A metavariable's spine holds terms of Core in a lowered term too ([`MetavarSpine`]), so an embedding hands it on as it stands, shared with the scope the metavariable was born under.

mod transient;
pub use transient::{
    ArchivedAscribed, ArchivedBang, ArchivedEntryLabel, ArchivedFieldLabel, ArchivedHoleKey,
    ArchivedLoweredInfix, ArchivedLoweredNumLit, ArchivedLoweredSort, ArchivedMethod,
    ArchivedNumeral, ArchivedSortKey, ArchivedSortPlace, ArchivedStructEntry, ArchivedTransient,
    ArchivedWrittenAt, ArchivedWrittenField, ArchivedWrittenProj, ArchivedWrittenStruct,
    ArchivedWrittenTuple, Ascribed, Bang, EntryLabel, FieldLabel, HoleKey, LoweredInfix,
    LoweredNumLit, LoweredSort, Method, Numeral, SortKey, SortPlace, StructEntry, Transient,
    WrittenAt, WrittenField, WrittenProj, WrittenStruct, WrittenTuple,
};

mod matrix;
pub use matrix::{
    ArchivedArm, ArchivedLoweredElements, ArchivedLoweredGuard, ArchivedLoweredPattern,
    ArchivedLoweredSlot, ArchivedMatrix, ArchivedRow, ArchivedSubpattern, ArchivedWrittenPlace,
    Arm, Ending, LoweredElements, LoweredGuard, LoweredPattern, LoweredSlot, Matrix, Row,
    Subpattern, WrittenPlace,
};

mod builders;
pub use builders::{str_literal, syn_call};

mod keying;
pub use keying::{KeyedAs, Keying};

#[cfg(test)]
mod tests;

use {
    curios_common::{Plicity, recurse},
    curios_core::{
        Apply, Bound, Extent, Folded, Free, FuncType, Global, InductType, Instance, Item, Mention,
        Mentions, MetavarSpine, ReadItem, Scalars, Shaped, Storable, Struct, StructType, Subterm,
        Term, Traverse, Var, Visitor, looked,
    },
    std::{
        cell::OnceCell,
        collections::{BTreeSet, HashMap, HashSet},
        fmt,
        hash::{DefaultHasher, Hash, Hasher},
        iter, mem,
        ops::Deref,
        rc::Rc,
    },
};

/// A lowered term: an `Rc`-shared [`Node`] with its derivations, and the extent of the occurrence. See the module documentation.
#[derive(Clone)]
#[curios_archive::archived]
pub struct Lowered {
    extent: Option<Extent>,
    #[archived_recursive]
    inner: Rc<Shared>,
}

/// What a lowered term is: one of Core's shapes over lowered children, or a transient.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Node {
    Core(Subterm<Lowered>),
    Transient(Transient<Lowered>),
}

/// A lowered node and its derivations, shared by every occurrence, each derivation filled once, on first demand, from its children's. An archive keeps the node alone, and a restored one fills its derivations again.
#[curios_archive::archived]
struct Shared {
    #[archived_skip]
    scalars: OnceCell<Scalars>,
    #[archived_skip]
    mentions: OnceCell<Mentions>,
    /// Whether a transient stands in the node or beneath it.
    #[archived_skip]
    transient: OnceCell<bool>,
    /// The term of Core the node is, where no transient stands in it: the one an embedding made it from, or the one it was first read back as.
    #[archived_skip]
    core: OnceCell<Term>,
    node: Node,
}

/// A lowered term is a chain of `Rc`s as deep as its text nests, so its release descends as its walks do, inside [`recurse`]: the node is taken out and dropped there, and what is left is childless.
impl Drop for Shared {
    fn drop(&mut self) {
        let node = mem::replace(&mut self.node, Node::Transient(Transient::Derive));
        recurse(|| drop(node));
    }
}

impl Lowered {
    /// Where this occurrence was written.
    pub fn extent(&self) -> Option<Extent> {
        self.extent
    }

    /// Where a `let`'s value is placed: at its own extent, or at its body's where it is a function written by its head, which has none. The lowering and elaboration both ask, so one place names the `let` to each.
    pub fn place(&self) -> Option<Extent> {
        self.extent.or_else(|| match &**self {
            Node::Core(Subterm::Func(func)) => func.telescope.terminal().extent(),
            _ => None,
        })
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
                transient: OnceCell::new(),
                core: OnceCell::new(),
                node,
            }),
        }
    }

    /// `subterm`, the node of `term` over its children embedded: no transient stands in it, and read back it is `term`.
    fn embedding(subterm: Subterm<Lowered>, term: &Term) -> Self {
        Self {
            extent: None,
            inner: Rc::new(Shared {
                scalars: OnceCell::new(),
                mentions: OnceCell::new(),
                transient: OnceCell::from(false),
                core: OnceCell::from(term.clone().occurring_at(None)),
                node: Node::Core(subterm),
            }),
        }
    }

    /// The node's identity: one for every occurrence of one node, and for no other node while this term lives.
    pub fn identity(&self) -> usize {
        Rc::as_ptr(&self.inner) as usize
    }

    /// How many distinct nodes the term's graph holds: what a print's allowance is counted from.
    pub fn distinct_nodes(&self) -> usize {
        let mut walked = HashSet::new();
        self.each_occurrence(&mut walked, &mut |_| ());

        walked.len()
    }

    /// Hand `met` every occurrence the term's graph holds, itself first, a node's children read once however many occurrences hold it: `walked` keeps the nodes read, by their identity, so one set serves every term of a walk that reads several.
    pub fn each_occurrence(&self, walked: &mut HashSet<usize>, met: &mut impl FnMut(&Lowered)) {
        met(self);
        if walked.insert(self.identity()) {
            recurse(|| {
                self.any_child_term(&mut |child| {
                    child.each_occurrence(walked, met);
                    false
                })
            });
        }
    }

    /// The node, taken out of the handle where no other occurrence holds it, and copied otherwise.
    pub fn into_node(self) -> Node {
        looked();

        match Rc::try_unwrap(self.inner) {
            // Swapped out rather than moved out: a type that drops itself cannot have a field moved away, and the husk left behind is childless.
            Ok(mut shared) => mem::replace(&mut shared.node, Node::Transient(Transient::Derive)),
            Err(shared) => shared.node.clone(),
        }
    }

    /// Whether `pred` holds of a direct child term: a shape's, or a transient's, a scope's body read closed over its binders.
    pub fn any_child_term(&self, pred: &mut dyn FnMut(&Lowered) -> bool) -> bool {
        match self.look() {
            Node::Core(subterm) => subterm.any_child_term(pred),
            Node::Transient(transient) => transient.subterms().any(pred),
        }
    }

    /// Whether a transient stands in this term: what the walk that opens a declaration's holes and sorts asks before it reads a subterm, and passes over it where none does.
    pub fn has_transient(&self) -> bool {
        *self.inner.transient.get_or_init(|| {
            recurse(|| match self.look() {
                Node::Core(subterm) => subterm.any_child_term(&mut |child| child.has_transient()),
                Node::Transient(_) => true,
            })
        })
    }

    /// The name at the head of an application spine, descending through curried heads: the declaration it references, written or at an instance, or the free variable it is. A bare name reports itself; anything else is `None`.
    pub fn head_name(&self) -> Option<Mention> {
        let mut term = self;
        loop {
            match term.look() {
                Node::Core(Subterm::Apply(Apply { head, .. })) => term = head,
                Node::Core(Subterm::Instance(Instance { name, .. }))
                | Node::Transient(Transient::Name(name)) => {
                    return Some(Mention::Declaration(*name));
                }
                Node::Core(Subterm::Var(var)) => {
                    return var.as_free().copied().map(Mention::Local);
                }
                _ => return None,
            }
        }
    }

    /// The term of Core this is, where no transient stands in it: an embedded node as the term [`embed`] made it from, and any other made once from its children's and kept on it.
    pub fn core(&self) -> Option<Term> {
        (!self.has_transient()).then(|| Disembed.term(self))
    }

    /// This term with each part of it that is a term of Core as `rewrite` makes it, a part taken whole at the outermost node no transient stands in: a written term rewritten over the terms elaboration holds in it, where the names it applies and the places it leaves open are its own.
    pub fn map_core(&self, mut rewrite: impl FnMut(&Term) -> Lowered) -> Lowered {
        self.traverse(&mut Rewrite::new(|part: &Lowered| {
            part.core().map(|held| rewrite(&held))
        }))
    }

    /// Whether any variable some scope opened occurs in this term.
    pub fn has_local_free(&self) -> bool {
        self.scalars().newest_local.is_some()
    }

    /// Whether this term references the declaration `name`.
    pub fn mentions_declaration(&self, name: &Global) -> bool {
        self.mentions().contains(Mention::Declaration(*name))
    }

    /// Whether `name` occurs free in this term: answered by the newest local the node keeps where that decides — none as new as it, or it the newest — and by the term's mentions otherwise.
    pub fn mentions_free(&self, name: &Free) -> bool {
        match self.newest_local() {
            None => false,
            Some(newest) if newest < name.index() => false,
            Some(newest) if newest == name.index() => true,
            Some(_) => self.mentions().contains(Mention::Local(*name)),
        }
    }

    /// The node `inner` holds, at this occurrence's extent.
    fn at(&self, inner: &Rc<Shared>) -> Self {
        Self {
            extent: self.extent,
            inner: Rc::clone(inner),
        }
    }

    /// This term's node, as one look.
    fn look(&self) -> &Node {
        looked();

        &self.inner.node
    }

    fn scalars(&self) -> Scalars {
        *self.inner.scalars.get_or_init(|| {
            recurse(|| match self.look() {
                Node::Core(subterm) => Scalars::of(subterm),
                Node::Transient(transient) => transient_scalars(transient),
            })
        })
    }
}

/// A transient's scalars, each read off its children as a shape's are: it holds no variable, metavariable or level of its own, and reaches past the binders above it as far as they do ([`Transient::reach`]).
fn transient_scalars(transient: &Transient<Lowered>) -> Scalars {
    let mut hasher = DefaultHasher::new();
    transient.hash(&mut hasher);

    Scalars::over(
        Folded {
            reach: transient.reach(),
            ..Folded::over(transient.subterms())
        },
        hasher.finish(),
    )
}

/// One of Core's shapes as a lowered node.
impl From<Subterm<Lowered>> for Lowered {
    fn from(subterm: Subterm<Lowered>) -> Self {
        Self::new(Node::Core(subterm))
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
        self.look()
    }
}

/// A lowered term prints as its node: its extent and caches are no part of what it is.
impl fmt::Debug for Lowered {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.inner.node.fmt(formatter)
    }
}

/// One node is one term, and two nodes of two hashes are two terms, each answered before the nodes are compared. Two terms no transient stands in are one where the terms of Core they are ([`Lowered::core`]) are: a scope's equality reads no place, so nothing a lowered node holds beside its term tells two apart, and a term's equality compares a pair of shared nodes once, where a comparison of the nodes takes every path to it.
///
/// **It asks what a term is, and not what its node keeps.** A walk that binds, opens or rewrites a term makes nodes that keep no term of Core, so one body opened twice is two graphs of them, whose trees may be exponential in their depth. Each node is read back once, and keeps what it was read as.
///
/// A node a transient stands in is compared child by child, down to the terms none stands in.
impl PartialEq for Lowered {
    fn eq(&self, other: &Self) -> bool {
        if Rc::ptr_eq(&self.inner, &other.inner) {
            return true;
        }
        if self.scalars().hash != other.scalars().hash {
            return false;
        }

        match (self.core(), other.core()) {
            (Some(this), Some(that)) => this == that,
            _ => recurse(|| self.look() == other.look()),
        }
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
    fn any_term(&self, pred: &mut dyn FnMut(&Lowered) -> bool) -> bool {
        pred(self)
    }

    fn reach(&self) -> usize {
        self.scalars().reach
    }

    fn has_metavar(&self) -> bool {
        self.scalars().has_metavar
    }

    fn has_universe_meta(&self) -> bool {
        self.scalars().has_universe_meta
    }

    /// A shape's mentions are its children's and its own reference's; a transient's are its children's, and the declaration a written name or a method's concept names.
    fn mentions(&self) -> Mentions {
        self.inner
            .mentions
            .get_or_init(|| {
                recurse(|| match self.look() {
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
    /// Where the lowering wrote the binder among its declaration's written binders: what elaboration reads of a binder it opens.
    type Place = WrittenPlace;
    /// A header's `Type` or `Prop` as any sort is lowered: a term whose level is minted where the declaration's attempt opens, under the key that places it among the sorts its declaration writes.
    type Sort = Self;

    fn sorted(sort: &Self) -> Self {
        sort.clone()
    }

    fn binder(binder: &Free) -> Self {
        Lowered::from(Subterm::Var(Var::free(*binder)))
    }

    /// A spine holds terms of Core, so none of its entries is a lowered child.
    fn spine_entries<'a>(_: &'a MetavarSpine) -> impl Iterator<Item = &'a Self>
    where
        Self: 'a,
    {
        iter::empty()
    }

    fn newest_local(&self) -> Option<u64> {
        self.scalars().newest_local
    }

    fn has_universe_data(&self) -> bool {
        self.scalars().has_universe_data
    }

    fn has_universes(&self) -> bool {
        self.scalars().has_universes
    }

    fn states_proofs(&self) -> bool {
        self.scalars().states_proofs
    }

    fn shifted<B: Bound<Lowered>>(value: &B, amount: usize) -> B {
        value.traverse(&mut Rebind::new(None, &mut |depth, var| {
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
        value.traverse(&mut Rebind::new(Some(oldest), &mut |depth, var| {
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
        value.traverse(&mut Rebind::new(None, &mut |depth, var| {
            var.as_bound().and_then(|index| {
                index.checked_sub(depth).map(|delta| match delta < count {
                    true => term(delta).shift(depth),
                    false => Lowered::from(Subterm::Var(Var::bound(index - count))),
                })
            })
        }))
    }

    fn has_loose<B: Bound<Lowered>>(value: &B, index: usize) -> bool {
        let mut loose = Loose {
            depth: 0,
            index,
            found: false,
            read: HashSet::new(),
        };
        value.traverse(&mut loose);
        loose.found
    }

    fn shape(&self) -> Option<&Subterm<Lowered>> {
        match self.look() {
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

    /// A structure literal as it was written builds its structure as the value it elaborates to does, so its head is reached beside the heads of Core's own constructions, and so is the structure a struct pattern takes apart, of a row or of a bind guard.
    fn reaches(&self) -> BTreeSet<Global> {
        let mut names = self
            .mentions()
            .declarations()
            .copied()
            .collect::<BTreeSet<_>>();
        self.each_occurrence(&mut HashSet::new(), &mut |occurrence| match &**occurrence {
            Node::Core(Subterm::InductType(node)) => {
                names.insert(node.name);
            }
            Node::Core(Subterm::Variant(node)) => {
                names.insert(node.name);
            }
            Node::Core(Subterm::StructType(node)) => {
                names.insert(node.name);
            }
            Node::Core(Subterm::Struct(node)) => {
                names.insert(node.name);
            }
            Node::Transient(Transient::Struct(literal)) => {
                names.insert(literal.name);
            }
            Node::Transient(Transient::Matrix(matrix)) => {
                for row in matrix.rows() {
                    row.pattern().structures(&mut names);
                    for guard in row.guards() {
                        if let LoweredGuard::Binds { pattern, .. } = guard {
                            pattern.structures(&mut names);
                        }
                    }
                }
            }
            _ => {}
        });

        names
    }
}

/// A module stores its lowered items each as a blob of its own, and never as a member of a run, which is how elaborated items are packed.
impl Storable for Lowered {
    fn item_reader() -> Box<ReadItem<Lowered>> {
        Box::new(|part| match part.member {
            None => curios_archive::from_bytes::<Item<Lowered>>(part.bytes.as_slice()),
            Some(_) => Err("a lowered item is a member of no run".to_string()),
        })
    }
}

/// A walk of a lowered term that replaces its variables, standing at the depth of the binders it has entered: what shifting, capturing and instantiating are. A variable is replaced at its node, by a lowered term of any form, the occurrence keeping its extent. A subterm the walk cannot change is handed back whole — one whose reach its depth covers, holding no local as new as the oldest binder a capture binds — and a node it rebuilt at one depth is rebuilt there once, since a replacement is a function of the variable and the depth alone.
///
/// **One type for every caller, its hook behind a pointer**, as Core's walk is ([`curios_core::Visit`]): one generic over the hook is compiled whole again for each kind of value shifted, captured or instantiated.
struct Rebind<'f> {
    depth: usize,
    /// The oldest binder a capture binds, a local no older than which it replaces.
    oldest: Option<u64>,
    var: VariableRewrite<'f>,
    /// Each node rebuilt, by its address and the depth it was rebuilt at, held beside its rebuild so the address names it for as long as the walk does.
    rebuilt: HashMap<(usize, usize), (Lowered, Lowered)>,
}

/// What replaces a variable at the depth a [`Rebind`] stands at, or `None` where it stands.
type VariableRewrite<'f> = &'f mut (dyn FnMut(usize, &Var) -> Option<Lowered> + 'f);

impl<'f> Rebind<'f> {
    fn new(oldest: Option<u64>, var: VariableRewrite<'f>) -> Self {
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

impl Visitor<Lowered> for Rebind<'_> {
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
        let rebuilt = recurse(|| match term.look() {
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

    /// A walk of a lowered term into itself keeps each binder's written place.
    fn place(&mut self, place: WrittenPlace) -> WrittenPlace {
        place
    }

    /// The entries are terms of Core, rewritten by Core's walk at the depth this one stands at, so what replaces a variable in one is a term of Core.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        spine.rebound(self.depth, self.oldest, |depth, var| {
            (self.var)(depth, var).map(|replaced| {
                let replaced = replaced
                    .core()
                    .expect("what replaces a variable in a metavariable's spine is a term of Core");

                (*replaced).clone()
            })
        })
    }

    fn enter_scope(&mut self, amount: usize) {
        self.depth += amount;
    }

    fn leave_scope(&mut self, amount: usize) {
        self.depth -= amount;
    }
}

/// The walk [`Lowered::core`] is, over a term no transient stands in: each node is read back as the term it keeps, made from its children's where it keeps none yet, and stops at a node that keeps one, as every embedded node does.
struct Disembed;

impl Visitor<Lowered, Term> for Disembed {
    fn term(&mut self, term: &Lowered) -> Term {
        let made = term.inner.core.get_or_init(|| {
            let Node::Core(subterm) = term.look() else {
                unreachable!("a term no transient stands in is one of Core's shapes at every node")
            };

            Term::from(recurse(|| subterm.traverse(self)))
        });

        made.clone().occurring_at(term.extent())
    }

    /// A variable is read back as it stands.
    fn var(&mut self, _: &Var) -> Option<Subterm<Term>> {
        None
    }

    /// Core's term keeps nothing of a binder.
    fn place(&mut self, _: WrittenPlace) {}

    /// A spine holds terms of Core in either term.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        spine.clone()
    }

    /// Reading a term back replaces no variable, so the depth it stands at changes nothing.
    fn enter_scope(&mut self, _: usize) {}

    fn leave_scope(&mut self, _: usize) {}
}

/// What replaces a node of a [`Rewrite`], or `None` where it stands.
type NodeRewrite<'f> = Box<dyn FnMut(&Lowered) -> Option<Lowered> + 'f>;

/// A walk of a lowered term that replaces nodes where they stand, at whatever depth: `rewrite` answers what replaces a node, the node itself where the walk passes over it, or nothing for one rebuilt over its children. A node is answered for once, by its identity, however many occurrences hold it, and what replaces an occurrence stands at the extent it stood at.
pub struct Rewrite<'f> {
    /// Behind a pointer, so the walk is one type and is compiled once.
    rewrite: NodeRewrite<'f>,
    /// Each node rewritten, by its address, held beside what it was rewritten to so the address names it for as long as the walk does.
    rewritten: HashMap<usize, (Lowered, Lowered)>,
}

impl<'f> Rewrite<'f> {
    pub fn new(rewrite: impl FnMut(&Lowered) -> Option<Lowered> + 'f) -> Self {
        Self {
            rewrite: Box::new(rewrite),
            rewritten: HashMap::new(),
        }
    }
}

impl Visitor<Lowered> for Rewrite<'_> {
    fn term(&mut self, term: &Lowered) -> Lowered {
        let key = term.identity();
        if let Some((_, rewritten)) = self.rewritten.get(&key) {
            return term.at(&rewritten.inner);
        }
        let rewritten = match (self.rewrite)(term) {
            Some(replaced) => replaced,
            None => recurse(|| match term.look() {
                Node::Core(subterm) => Lowered::from(subterm.traverse(self)),
                Node::Transient(transient) => Lowered::from(transient.traverse(self)),
            }),
        };
        let rewritten = term.at(&rewritten.inner);
        self.rewritten
            .insert(key, (term.clone(), rewritten.clone()));
        rewritten
    }

    /// A variable is a node [`Visitor::term`] answers for like any other.
    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    /// A walk of a lowered term into itself keeps each binder's written place.
    fn place(&mut self, place: WrittenPlace) -> WrittenPlace {
        place
    }

    /// A spine holds terms of Core, none of them a node of the term walked.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        spine.clone()
    }

    /// A node is replaced as it stands, so the depth the walk is at changes nothing.
    fn enter_scope(&mut self, _: usize) {}

    fn leave_scope(&mut self, _: usize) {}
}

/// A walk of a lowered term that asks whether one loose index occurs in it, standing at the depth of the binders it has entered and changing nothing: each node is read once at a depth, and one that reaches no further than the index is passed over.
struct Loose {
    depth: usize,
    index: usize,
    found: bool,
    /// Each node read, by its address and the depth it was read at: the term walked holds every one for as long as the walk does.
    read: HashSet<(usize, usize)>,
}

impl Visitor<Lowered> for Loose {
    fn term(&mut self, term: &Lowered) -> Lowered {
        if self.found || term.reach() <= self.depth + self.index {
            return term.clone();
        }
        if let Node::Core(Subterm::Var(var)) = &**term {
            self.found = var.as_bound() == Some(self.depth + self.index);
            return term.clone();
        }
        if self.read.insert((term.identity(), self.depth)) {
            recurse(|| match term.look() {
                Node::Core(subterm) => drop(subterm.traverse(self)),
                Node::Transient(transient) => drop(transient.traverse(self)),
            });
        }
        term.clone()
    }

    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    /// A walk of a lowered term into itself keeps each binder's written place.
    fn place(&mut self, place: WrittenPlace) -> WrittenPlace {
        place
    }

    /// The entries are terms of Core, each asked the index at the depth this walk stands at.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        self.found = self.found || spine.has_loose(self.depth + self.index);

        spine.clone()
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
    Embed::default().embed(term)
}

/// [`embed`] with no part of `term` placed in a text: a term elaboration finished, read again as it is and not as what an author wrote where it came from.
pub fn embed_unplaced(term: &Term) -> Lowered {
    Embed {
        unplaced: true,
        ..Embed::default()
    }
    .term(term)
}

/// [`embed_unplaced`] as an author leaves a term: each part elaboration writes where an author leaves it unsaid ([`Visitor::unsaid`]) is a hole where `unsaid` leaves it out, to be asked for again where the term is read.
pub fn embed_unsaid(term: &Term, unsaid: &mut dyn Unsaid) -> Lowered {
    Embed {
        unplaced: true,
        unsaid: Some(unsaid),
        ..Embed::default()
    }
    .term(term)
}

/// What of a finished term is asked for again ([`embed_unsaid`]).
pub trait Unsaid {
    /// Whether `part`, which its author may leave unsaid, is.
    fn leaves_out(&self, part: &Term) -> bool;

    /// The marks `family`, a family or a structure, takes its parameters under: a type its author writes leaves a hidden one unsaid.
    fn parameter_marks(&self, family: &Global) -> Vec<Plicity>;

    /// The marks of the fields of `structure`: its literal's author leaves a hidden one unsaid.
    fn field_marks(&self, structure: &Global) -> Vec<Plicity>;

    fn hole(&mut self) -> Lowered;
}

/// The walk [`embed`] is: each node embedded once, by its identity, held beside its embedding so the identity names it for as long as the walk does.
///
/// Held on to, it embeds terms that are parts of one another once among them all: what is left of a chain at each of its links is a part of what was left at the link before.
#[derive(Default)]
pub struct Embed<'e> {
    embedded: HashMap<usize, (Term, Lowered)>,
    /// Whether each part is embedded without its place in the text.
    unplaced: bool,
    unsaid: Option<&'e mut dyn Unsaid>,
    /// How many parts were so left out.
    left_out: usize,
}

impl Embed<'_> {
    fn subterm(&mut self, term: &Term) -> Subterm<Lowered> {
        match &**term {
            // Which of its operands an operation is at is told by its signature.
            Subterm::Intrinsic(intrinsic) if self.unsaid.is_some() => {
                let mut types_at = intrinsic.types_at().into_iter();

                Subterm::Intrinsic(intrinsic.map(|operand| {
                    let is_type_at = types_at
                        .next()
                        .expect("a signature states every operand of its operation");

                    match is_type_at {
                        true => self.unsaid(operand),
                        false => self.term(operand),
                    }
                }))
            }
            Subterm::InductType(InductType {
                name,
                universes,
                params,
                indices,
            }) => Subterm::InductType(InductType {
                name: *name,
                universes: universes.clone(),
                params: self.marked(params, |unsaid| unsaid.parameter_marks(name)),
                indices: indices.iter().map(|index| self.term(index)).collect(),
            }),
            Subterm::StructType(StructType {
                name,
                universes,
                params,
            }) => Subterm::StructType(StructType {
                name: *name,
                universes: universes.clone(),
                params: self.marked(params, |unsaid| unsaid.parameter_marks(name)),
            }),
            Subterm::Struct(Struct {
                name,
                universes,
                params,
                fields,
            }) => Subterm::Struct(Struct {
                name: *name,
                universes: universes.clone(),
                params: params.iter().map(|param| self.unsaid(param)).collect(),
                fields: self.marked(fields, |unsaid| unsaid.field_marks(name)),
            }),
            subterm => subterm.traverse(self),
        }
    }

    /// `parts`, a hidden one of which its author may leave unsaid, by the marks a declaration gives them.
    fn marked(
        &mut self,
        parts: &[Term],
        marks: impl FnOnce(&dyn Unsaid) -> Vec<Plicity>,
    ) -> Vec<Lowered> {
        let Some(unsaid) = &self.unsaid else {
            return parts.iter().map(|part| self.term(part)).collect();
        };

        marks(&**unsaid)
            .into_iter()
            .zip(parts)
            .map(|(mark, part)| match mark {
                Plicity::Explicit => self.term(part),
                Plicity::Implicit | Plicity::Witness => self.unsaid(part),
            })
            .collect()
    }
}

impl Embed<'_> {
    /// [`embed`], sharing each node this walk has embedded before.
    pub fn embed(&mut self, term: &Term) -> Lowered {
        self.term(term)
    }
}

impl Visitor<Term, Lowered> for Embed<'_> {
    fn term(&mut self, term: &Term) -> Lowered {
        let embedded = match self.embedded.get(&term.identity()) {
            Some((_, embedded)) => embedded.clone(),
            None => {
                let left_out = self.left_out;
                let subterm = recurse(|| self.subterm(term));
                // One with a part left out is no term of Core as it stands, and its holes are its occurrence's own.
                match self.left_out == left_out {
                    true => {
                        let embedded = Lowered::embedding(subterm, term);
                        self.embedded
                            .insert(term.identity(), (term.clone(), embedded.clone()));
                        embedded
                    }
                    false => Lowered::new(Node::Core(subterm)),
                }
            }
        };
        Lowered {
            extent: term.extent().filter(|_| !self.unplaced),
            inner: embedded.inner,
        }
    }

    fn unsaid(&mut self, part: &Term) -> Lowered {
        match &mut self.unsaid {
            Some(unsaid) if unsaid.leaves_out(part) => {
                self.left_out += 1;

                unsaid.hole()
            }
            _ => self.term(part),
        }
    }

    /// A variable is embedded as it stands.
    fn var(&mut self, _: &Var) -> Option<Subterm<Lowered>> {
        None
    }

    /// A binder of a term elaboration built is one no lowering wrote.
    fn place(&mut self, (): ()) -> WrittenPlace {
        WrittenPlace::default()
    }

    /// A spine holds terms of Core in either term.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        spine.clone()
    }

    /// An embedding replaces no variable, so the depth it stands at changes nothing.
    fn enter_scope(&mut self, _: usize) {}

    fn leave_scope(&mut self, _: usize) {}
}
