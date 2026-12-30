//! De Bruijn machinery for the `core` stage's terms.
//!
//! `Scope`, `Telescope`, `Var` and the `Traverse` and `Bound` traits hold any term that is [`Shaped`], walked by a [`Visitor`] of it, into the same term or into another; `core`'s `Term` is one, its visitor into itself the `Visit` driver. `core` keeps its own `Subterm::traverse` (the big structural match, including its intrinsics) and plugs it into this machinery by implementing `Traverse` and `Bound`.

use {
    super::{
        Extent, Free, Global, Level, LevelHead, Mentions, MetavarSpine, Quality, Subterm, Term,
        UniverseError, UniverseMetaId, UniverseParam, Universes,
    },
    curios_common::{Keyed, Symbol},
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque},
        convert::Infallible,
        fmt,
        hash::Hash,
        mem,
        rc::Rc,
    },
};

mod telescope;
pub use telescope::*;

mod proof_binders;
pub use proof_binders::*;

// === Arity ===================================================================

/// A [`Scope`]'s binder count, lifted to the type level: the fixed arities ([`One`]/[`Two`]) make `close`/`open` take exactly-sized arrays, so an arity mismatch on the common eliminator shapes is a compile error; [`Many`] defers the check to a runtime assert.
pub trait Arity: Copy {
    /// The parameter-pack shape `close`/`open` accept: a fixed-size array reference for the static arities, a plain slice for [`Many`].
    type Params<'a, T: ?Sized + 'a>: AsRef<[&'a T]>;

    /// The number of binders this arity denotes.
    fn arity(&self) -> usize;
}

/// The static one-binder arity — `let` tails, telescope links, the `Nat` case split's successor arm.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct One;

impl One {
    /// The binder count as a constant, so `Params` can be the fixed-size array type `[&T; 1]`.
    pub(crate) const ARITY: usize = 1;
}

impl Arity for One {
    type Params<'a, T: ?Sized + 'a> = &'a [&'a T; Self::ARITY];

    fn arity(&self) -> usize {
        Self::ARITY
    }
}

/// The static two-binder arity — the `(head, tail)` cons arms of the `Bytes`/`List` case splits.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Two;

impl Two {
    /// The binder count as a constant, so `Params` can be the fixed-size array type `[&T; 2]`.
    pub(crate) const ARITY: usize = 2;
}

impl Arity for Two {
    type Params<'a, T: ?Sized + 'a> = &'a [&'a T; Self::ARITY];

    fn arity(&self) -> usize {
        Self::ARITY
    }
}

/// A runtime-chosen binder count, for scopes whose arity is data-dependent (inductive-match arms over constructor payloads, a recursion's members). `close`/`open` fall back to slices and assert the length instead of getting it checked at compile time.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Many(pub usize);

impl Arity for Many {
    type Params<'a, T: ?Sized + 'a> = &'a [&'a T];

    fn arity(&self) -> usize {
        self.0
    }
}

// === Var =====================================================================

/// How a variable is bound: free, by its identity, or bound, by its de Bruijn index. A reader that answers both cases matches on it ([`Var::binding`]); one that reads a free variable's identity asks [`Var::as_free`], and so answers a bound index as the case it is.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Binding {
    Free(Free),
    Bound(usize),
}

/// A locally-nameless variable: free (a [`Free`] identity naming a Γ assumption) or bound (a de Bruijn index into enclosing [`Scope`]s). Outside code builds free variables and lets the scope machinery convert them; the bound form is constructible all the same, so that a term may be built at the depth it will stand at and an adversarial one put to a checker, and what holds a term closed is the boundary that reads a position's reach (`curios_core::unfinished_of`) rather than who may spell an index.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Var {
    binding: Binding,
}

impl Var {
    /// A free occurrence of `name`; `Scope::close` (via `capture`) is what turns free occurrences into bound indices.
    pub fn free(name: Free) -> Self {
        Self {
            binding: Binding::Free(name),
        }
    }

    /// This occurrence's identity, if it is free.
    pub fn as_free(&self) -> Option<&Free> {
        match &self.binding {
            Binding::Free(free) => Some(free),
            Binding::Bound(_) => None,
        }
    }

    pub fn bound(index: usize) -> Self {
        Self {
            binding: Binding::Bound(index),
        }
    }

    pub fn as_bound(&self) -> Option<usize> {
        match &self.binding {
            Binding::Free(_) => None,
            &Binding::Bound(index) => Some(index),
        }
    }

    /// How this occurrence is bound.
    pub fn binding(&self) -> &Binding {
        &self.binding
    }
}

// === Bound ===================================================================

/// What a walk does at each place a shape holds something: a term, a variable, a metavariable's spine, a scope it enters and the labels it crosses, a level, a quality. Every shape's [`Traverse::traverse`] is written once against it, so a shape walks the same way whichever walk it is handed, and lands over `U`, the term the walk rebuilds each `T` it meets as.
///
/// [`Visit`] is the one visitor from a term into itself, every walk the compiler makes over a term being one of its modes.
pub trait Visitor<T: Shaped = Term, U: Shaped = T> {
    /// A term a shape holds, as the walk rebuilds it.
    fn term(&mut self, term: &T) -> U;

    /// [`Visitor::term`] of a part its author may leave unsaid, which elaboration then writes: a hidden argument, the parameters a constructor's value is at, a function's domain, a `let`'s type, a match's goal, and the element a split of a list is at. What else an author may is told by no form alone, and comes through [`Visitor::term`]: the type an operation is at by its signature ([`Intrinsic::types_at`](crate::Intrinsic::types_at)), a type's hidden parameter and a literal's hidden field by the declaration.
    fn unsaid(&mut self, part: &T) -> U {
        self.term(part)
    }

    /// A variable a shape holds, at the depth the walk stands at: what replaces it, where something does. A walk that replaces variables where it meets them as terms answers nothing here.
    fn var(&mut self, var: &Var) -> Option<Subterm<U>>;

    /// A metavariable's spine as the walk makes it: its entries are terms of Core whichever term the walk reads, so a walk into another term hands it on as it stands.
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine;

    /// Stand `amount` binders deeper, for a shape that walks a chain of binders a link at a time rather than a scope at once ([`Visitor::scope`]). Paired with [`Visitor::leave_scope`] in the reverse order the links were entered.
    fn enter_scope(&mut self, amount: usize);

    /// Stand `amount` binders back out, as [`Visitor::enter_scope`] stood in.
    fn leave_scope(&mut self, amount: usize);

    /// The labels of a scope the walk crosses: nothing to a walk that reads none.
    fn cross(&mut self, _labels: &Option<Vec<Label<T::Place>>>) {}

    /// What the term the walk builds keeps of a binder the term it walks keeps `place` of ([`Shaped::Place`]): the place itself for a walk from a term into itself, and what the other term keeps of a binder it was not written with for a walk between two.
    fn place(&mut self, place: T::Place) -> U::Place;

    /// A level a shape holds, through the walk: as it is, to a walk that reads none.
    fn level(&mut self, level: &Level) -> Level {
        level.clone()
    }

    /// A sort's quality, through the walk: as it is, to a walk that reads none.
    fn quality(&mut self, quality: &Quality) -> Quality {
        *quality
    }

    /// An occurrence's instance through the walk: each level through [`Visitor::level`] and each quality through [`Visitor::quality`].
    fn universes(&mut self, universes: &Universes) -> Universes {
        Universes {
            levels: universes
                .levels
                .iter()
                .map(|level| self.level(level))
                .collect(),
            qualities: universes
                .qualities
                .iter()
                .map(|quality| self.quality(quality))
                .collect(),
        }
    }

    /// A scope, its labels crossed and its body walked under its binders.
    fn scope<A: Arity, B: Traverse<T, U>>(
        &mut self,
        scope: &Scope<A, B, T::Place>,
    ) -> Scope<A, B::Into, U::Place>
    where
        Self: Sized,
    {
        self.cross(&scope.labels);
        self.enter_scope(scope.arity.arity());
        let body = scope.body.traverse(self).into();
        self.leave_scope(scope.arity.arity());

        Scope {
            arity: scope.arity,
            labels: self.labels(&scope.labels),
            body,
        }
    }

    /// The labels of a scope of the term the walk walks, as a scope of the term it builds holds them: each with its hint and its proof mark, at the place [`Visitor::place`] answers.
    fn labels(&mut self, labels: &Option<Vec<Label<T::Place>>>) -> Option<Vec<Label<U::Place>>> {
        labels.as_ref().map(|labels| {
            labels
                .iter()
                .map(|label| label.placed(self.place(label.place())))
                .collect()
        })
    }
}

/// A value holding terms of `T`, rebuilt by a walk as the same value over `U`, its `Into`: the walk into the same term ([`Bound`]'s), and the walk that embeds a value into another term, are one text for each shape.
pub trait Traverse<T: Shaped, U: Shaped = T> {
    /// This value over `U`.
    type Into;

    /// Rebuild the value through `visit`: every term it holds through [`Visitor::term`], or [`Visitor::unsaid`] where its author may leave it out, every scope through [`Visitor::scope`], every variable through [`Visitor::var`]. The single intrinsic [`Bound`] is defined from — implementations must route every place through the visitor so depth tracking, pruning, and the rewrite hook fire.
    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> Self::Into;
}

/// A syntactic category the de Bruijn machinery can operate on: anything that can rebuild itself under a variable-visiting [`Visit`] and report its `reach`. Implemented by `Term`/`Subterm` (the big structural match lives in `term/subterm.rs`), [`Telescope`], and `()` (a Σ-telescope's trailing payload); `shift`, `capture` and `instantiate` are derived from [`Traverse::traverse`] into the same term alone, and `mentions` is each carrier's own, read off its terms' memoized sets.
pub trait Bound<T: Shaped = Term>:
    Traverse<T, T, Into = Self> + Sized + Clone + Eq + Hash + fmt::Debug
{
    /// Number of outer de Bruijn binders this term depends on: `1 + max escaping bound index`, or `0` if none. A term with `reach <= depth` contains no bound index `>= depth`, so `shift`/`instantiate` at that depth are the identity on it.
    fn reach(&self) -> usize;

    /// Whether an elaboration metavariable occurs in this value.
    fn has_metavar(&self) -> bool;

    /// Whether a level in this value holds a universe metavariable: the third answer the zonk-evidence boundary asks, since a level stands in a term's node and in no metavariable of its own.
    fn has_universe_meta(&self) -> bool;

    /// `true` iff the term has no loose de Bruijn indices — i.e. it's not floating inside some outer scope.
    fn closed(&self) -> bool {
        self.reach() == 0
    }

    /// De Bruijn weakening: add `amount` to every loose bound index (`>= depth`), making room for that many new enclosing binders when a term is moved under them. Index-monotonic, so the traversal prunes by `reach`, and a node more than one owner holds is shifted once per depth.
    fn shift(&self, amount: usize) -> Self {
        T::shifted(self, amount)
    }

    /// The closing half of the locally-nameless discipline: turn free occurrences of `binders` into bound indices (position in `binders`, offset by the current depth) while shifting already-loose indices past the new binders. `Scope::close` is this plus the name bookkeeping. Rewrites *free* names, so it can never be pruned by `reach`.
    ///
    /// Memoized on node identity and depth, so a DAG-shaped input — the weak-head form of a web of definitions each naming the one before it twice, whose tree is `2^n` — is captured in its own size and not its tree's. And a subterm whose every local is older than each binder, with no loose index to shift, is handed back unwalked, since nothing in it is a binder's occurrence. Binders are minted as they are opened and closed innermost first, so a body's own locals are older than the binder closing it: a nest of lambdas whose bodies name only an outer binder closes each lambda without walking the lambdas within it.
    fn capture(&self, binders: &[&Free]) -> Self {
        T::captured(self, binders.len(), oldest_local(binders), |name| {
            binders.iter().position(|&candidate| name == candidate)
        })
    }

    /// The opening half of the locally-nameless discipline: substitute the outermost `terms.len()` loose bound indices with `terms` (each shifted by the depth it lands under) and re-tighten the loose indices beyond them. `Scope::open` is this plus the arity check; effects depend only on indices `>= depth`, so the traversal prunes by `reach`, and a node more than one owner holds is instantiated once per depth.
    fn instantiate(&self, terms: &[&T]) -> Self {
        self.instantiate_by(terms.len(), |delta| terms[delta].clone())
    }

    /// [`Bound::instantiate`] of `count` terms, `term` handing out the one for each index, innermost first, where an occurrence of it is met: for a caller that holds them in another order, or makes one only where it is read, so an instantiation costs what the instantiated value holds rather than every term it could have named.
    fn instantiate_by(&self, count: usize, term: impl FnMut(usize) -> T) -> Self {
        T::instantiated(self, count, term)
    }

    /// Whether any term this value holds satisfies `pred`, short-circuiting on the first hit: the one read-only walk over a value's terms, each handed to `pred` whole, so a caller recurses or memoizes inside it as a term's own accessors do. A scope's body is handed over closed, its binders' occurrences bound indices there.
    fn any_term(&self, pred: &mut dyn FnMut(&T) -> bool) -> bool;

    /// What this value mentions, the declarations it references and the free variables it holds: the union of its terms' memoized sets ([`Term::mentions`]), so a value is read in the size of those sets and never by a walk of its tree, which a value whose terms share their nodes holds once for every path.
    fn mentions(&self) -> Mentions;
}

/// What Core's shapes and items ask of the term they hold, whichever term it is: the facts a shape states of itself from its children's, beside what [`Bound`] answers of any value; how the term is shifted, captured and instantiated, the walks [`Bound`]'s locally-nameless operations make over a value holding it; and what a node is. Each term states its own walks, since what replaces a variable, and what a walk keeps of the nodes it meets, is the term's: [`Term`]'s are modes of [`Visit`], pruned by reach and memoized on its nodes.
pub trait Shaped: Bound<Self> {
    /// What a scope of this term keeps of a binder it closes over, beside the hint and the proof mark every label holds ([`Label`]): nothing for Core's term, and for a term a stage above Core writes, what that stage reads of its binders. No part of a scope's identity, as its label is none.
    type Place: Copy + Default + Eq + Hash + fmt::Debug;

    /// What a declaration over this term states the sort it is declared into as: the sort itself for Core's term, and for a term a stage above Core writes, whose levels are not minted yet, the term that writes it.
    type Sort: Traverse<Self, Into = Self::Sort> + Clone + Eq + fmt::Debug;

    /// `sort` as this term: what the type of a declaration's former ends in.
    fn sorted(sort: &Self::Sort) -> Self;

    /// The variable `binder` is, as this term: what a walk hands a reader that opens a binder.
    fn binder(binder: &Free) -> Self;

    /// The entries of `spine` that are children of the node holding it: every one for Core's term, and none for a term above Core, whose node holds terms of Core there and reads what it needs of them off the spine.
    fn spine_entries<'a>(spine: &'a MetavarSpine) -> impl Iterator<Item = &'a Self>
    where
        Self: 'a;

    /// The newest binder occurring free in the term, by its index, or `None` where no local does.
    fn newest_local(&self) -> Option<u64>;

    /// Whether a level or quality is held anywhere in the term, a variable's or a constant's.
    fn has_universe_data(&self) -> bool;

    /// Whether an occurrence's instance is held anywhere in the term.
    fn has_universes(&self) -> bool;

    /// Whether a function literal or a `let` occurs in the term, whose binders state whether they bind a proof.
    fn states_proofs(&self) -> bool;

    /// `value` with every loose bound index raised by `amount` ([`Bound::shift`]).
    fn shifted<B: Bound<Self>>(value: &B, amount: usize) -> B;

    /// `value` with each free name `place` answers an index for bound at it, among `count` binders the oldest of which is `oldest` ([`Bound::capture`]).
    fn captured<B: Bound<Self>>(
        value: &B,
        count: usize,
        oldest: u64,
        place: impl Fn(&Free) -> Option<usize>,
    ) -> B;

    /// `value` with its outermost `count` loose bound indices replaced by what `term` hands out for each ([`Bound::instantiate_by`]).
    fn instantiated<B: Bound<Self>>(value: &B, count: usize, term: impl FnMut(usize) -> Self) -> B;

    /// Whether the loose bound index `index` occurs in `value` ([`Scope::uses`]).
    fn has_loose<B: Bound<Self>>(value: &B, index: usize) -> bool;

    /// The node as one of Core's shapes over this term, where it is one.
    fn shape(&self) -> Option<&Subterm<Self>>;

    /// Whether this type, read as written and unfolding nothing, ends in a sort past every function's telescope ([`Term::ends_in_sort`]).
    fn ends_in_sort(&self) -> bool;

    /// The top-level names the term reaches: the declarations it references, and the nominal ones it names, by a former, a value, a field read or a match, which no reference records ([`Term::reaches`]).
    fn reaches(&self) -> BTreeSet<Global>;
}

impl<T: Shaped, U: Shaped> Traverse<T, U> for Vec<T> {
    type Into = Vec<U>;

    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> Vec<U> {
        self.iter().map(|target| visit.term(target)).collect()
    }
}

/// A constructor's index targets, which is all its signature's terminal carries: the family and its parameters are fixed by the declaration, so nothing else in a terminal is information.
impl<T: Shaped> Bound<T> for Vec<T> {
    fn any_term(&self, pred: &mut dyn FnMut(&T) -> bool) -> bool {
        self.iter().any(pred)
    }

    fn reach(&self) -> usize {
        self.iter().map(Bound::reach).max().unwrap_or(0)
    }

    fn mentions(&self) -> Mentions {
        Mentions::union(self.iter().map(Bound::mentions))
    }

    fn has_metavar(&self) -> bool {
        self.iter().any(Bound::has_metavar)
    }

    fn has_universe_meta(&self) -> bool {
        self.iter().any(Bound::has_universe_meta)
    }
}

impl<T: Shaped, U: Shaped> Traverse<T, U> for () {
    type Into = ();

    fn traverse<V: Visitor<T, U>>(&self, _: &mut V) {}
}

impl<T: Shaped> Bound<T> for () {
    fn any_term(&self, _: &mut dyn FnMut(&T) -> bool) -> bool {
        false
    }

    fn reach(&self) -> usize {
        0
    }

    fn mentions(&self) -> Mentions {
        Mentions::empty()
    }

    fn has_metavar(&self) -> bool {
        false
    }

    fn has_universe_meta(&self) -> bool {
        false
    }
}

/// `value` with each free occurrence of a local of `binders` bound at its place among them, as [`Bound::capture`] binds it, whatever each binder carries beside its local.
fn captured<T: Shaped, B: Bound<T>, P, N: Labelled<P>>(value: &B, binders: &[&N]) -> B {
    let oldest = binders
        .iter()
        .map(|binder| binder.local().index())
        .min()
        .unwrap_or(u64::MAX);

    T::captured(value, binders.len(), oldest, |name| {
        binders
            .iter()
            .position(|candidate| candidate.local() == *name)
    })
}

/// The oldest of `binders`, which a capture passes over a subterm holding only older locals by; past every local where there is none.
pub fn oldest_local(binders: &[&Free]) -> u64 {
    binders
        .iter()
        .map(|binder| binder.index())
        .min()
        .unwrap_or(u64::MAX)
}

/// Every level `value` carries through `rewrite`, once per node: for a hook whose answer is a function of the level — a substitution, an instantiation, a check — or whose effect is idempotent. Every such caller walks what finalization and certification walk, and a solution stored as a reduct is a graph whose tree can be exponential in its depth. The first error `rewrite` answers in walk order is the result, and no level is asked after it; skipping a revisit leaves the order first occurrences are met in unchanged.
pub fn rewrite_universe_levels<B: Bound, E: 'static>(
    value: &B,
    rewrite: impl FnMut(&Level) -> Result<Level, E> + 'static,
) -> Result<B, E> {
    let rewrite = Rc::new(RefCell::new(rewrite));
    let error = Rc::new(RefCell::new(None));
    let rewrite_for_visit = Rc::clone(&rewrite);
    let error_for_visit = Rc::clone(&error);
    let mut visit = Visit::rewriting_levels_shared(
        Box::new(move |level| {
            if error_for_visit.borrow().is_some() {
                return level.clone();
            }
            match rewrite_for_visit.borrow_mut()(level) {
                Ok(level) => level,
                Err(found) => {
                    *error_for_visit.borrow_mut() = Some(found);
                    level.clone()
                }
            }
        }),
        Qualities::Kept,
    );
    let rewritten = value.traverse(&mut visit);
    match error.borrow_mut().take() {
        Some(error) => Err(error),
        None => Ok(rewritten),
    }
}

/// Every quality `value`'s sorts and instances carry through `rewrite`, its levels left as they are: for a hook whose answer is a function of the quality, a solver's answer read in or a check. A parameter the hook answers with is still its declaration's to bind.
pub fn rewrite_universe_qualities<B: Bound, E: 'static>(
    value: &B,
    rewrite: impl FnMut(&Quality) -> Result<Quality, E> + 'static,
) -> Result<B, E> {
    let mut rewrite = rewrite;
    let error = Rc::new(RefCell::new(None));
    let error_for_visit = Rc::clone(&error);
    let mut visit = Visit::rewriting_levels_shared(
        Box::new(|level| level.clone()),
        Qualities::Rewritten(Box::new(move |quality| {
            if error_for_visit.borrow().is_some() {
                return *quality;
            }
            match rewrite(quality) {
                Ok(quality) => quality,
                Err(found) => {
                    *error_for_visit.borrow_mut() = Some(found);
                    *quality
                }
            }
        })),
    );
    let rewritten = value.traverse(&mut visit);
    match error.borrow_mut().take() {
        Some(error) => Err(error),
        None => Ok(rewritten),
    }
}

/// The first quality one of `value`'s sorts or instances states that a declaration leaving `declared` sorts to its caller does not bind: a metavariable, or a parameter at or past `declared`.
pub fn open_quality<B: Bound>(value: &B, declared: usize) -> Option<Quality> {
    rewrite_universe_qualities(value, move |quality| match quality {
        Quality::Prop | Quality::Type => Ok(*quality),
        Quality::Param(param) if param.0 < declared => Ok(*quality),
        Quality::Param(_) | Quality::Meta(_) => Err(*quality),
    })
    .err()
}

/// Every universe metavariable of `value` that `answer` answers for, replaced by the answer. A parameter in an answer names the same parameter wherever it lands, since every level a declaration holds is read at that declaration's own context. Once per node; the first error is the result.
pub fn substitute_universe_metas<B: Bound>(
    value: &B,
    mut answer: impl FnMut(UniverseMetaId) -> Result<Option<Level>, UniverseError> + 'static,
) -> Result<B, UniverseError> {
    rewrite_universe_levels(value, move |level| {
        let mut replacements = BTreeMap::new();
        for meta in level.metas() {
            if let Some(found) = answer(meta)? {
                replacements.insert(meta, found);
            }
        }
        level.substitute(|head| match head {
            LevelHead::Param(_) => None,
            LevelHead::Meta(meta) => replacements.get(&meta).cloned(),
        })
    })
}

/// [`rewrite_universe_levels`] with each quality parameter of `value` as `qualities` states it beside the levels: the one walk that reads a declaration at an instance or at an assignment, after which no parameter is left. The first refusal of either hook is the result.
fn state_universes<B: Bound, E: 'static>(
    value: &B,
    levels: impl FnMut(&Level) -> Result<Level, E> + 'static,
    qualities: impl FnMut(&Quality) -> Result<Quality, E> + 'static,
) -> Result<B, E> {
    let (mut levels, mut qualities) = (levels, qualities);
    let error = Rc::new(RefCell::new(None));
    let (error_for_levels, error_for_qualities) = (Rc::clone(&error), Rc::clone(&error));
    let mut visit = Visit::rewriting_levels_shared(
        Box::new(move |level| {
            if error_for_levels.borrow().is_some() {
                return level.clone();
            }
            match levels(level) {
                Ok(level) => level,
                Err(found) => {
                    *error_for_levels.borrow_mut() = Some(found);
                    level.clone()
                }
            }
        }),
        Qualities::Rewritten(Box::new(move |quality| {
            if error_for_qualities.borrow().is_some() {
                return *quality;
            }
            match qualities(quality) {
                Ok(quality) => quality,
                Err(found) => {
                    *error_for_qualities.borrow_mut() = Some(found);
                    *quality
                }
            }
        })),
    );
    let rewritten = value.traverse(&mut visit);
    match error.borrow_mut().take() {
        Some(error) => Err(error),
        None => Ok(rewritten),
    }
}

/// `value` with each of its declaration's quality parameters as the quality `qualities` states for it, its levels left as they are: the declaration at one assignment of the sorts it leaves open.
///
/// An assignment is one of [`Quality::assignments`] of its declaration's own count, or an instance's sorts that count was checked against, and a declaration naming a sort past that count is refused before anything reads it at one (`curios-cert`'s `open_sort`), so a parameter an assignment states no sort for is a construction bug, and refused as one.
pub fn instantiate_qualities<B: Bound>(value: &B, qualities: &[Quality]) -> B {
    let qualities = qualities.to_vec();
    state_universes(
        value,
        |level| Ok(level.clone()),
        move |quality| quality.instantiate(&qualities),
    )
    .expect("an assignment states a sort for each parameter its declaration leaves open")
}

/// Substitute a scheme's own universe parameters by `arguments`: its level parameters by the levels the instance states, and its quality parameters by the qualities.
///
/// A parameter the instance states no argument for is refused, a level's as [`Level::instantiate`] refuses it and a sort's as [`Quality::instantiate`] does: left as it stands, it would name the reader's own parameter of that index. A closed term names no parameter past its declaration's count, and an instance states every one of them (`curios-cert`'s `universe_escape` and `Certifier::check_instance`), so a refusal here is a reader that took an instance unchecked.
///
/// Instance arity is the owning `UniverseContext`'s contract, checked against its declared `parameter_count` where the instance is typed.
pub fn instantiate_universes<B: Bound>(
    value: &B,
    arguments: &Universes,
) -> Result<B, UniverseError> {
    let levels = arguments.levels.clone();
    let qualities = arguments.qualities.clone();
    state_universes(
        value,
        move |level| level.instantiate(&levels),
        move |quality| quality.instantiate(&qualities),
    )
}

/// The universe metavariables the levels of `value` hold: each term it holds read by [`Term::any_universe_meta`], the one walk of a term's levels.
pub fn universe_metas<B: Bound>(value: &B) -> BTreeSet<UniverseMetaId> {
    let mut metas = BTreeSet::new();
    value.any_term(&mut |term: &Term| {
        term.any_universe_meta(|meta| {
            metas.insert(meta);
            false
        });
        false
    });
    metas
}

/// The universe parameters `value` mentions.
pub fn universe_params<B: Bound>(value: &B) -> BTreeSet<UniverseParam> {
    let params = Rc::new(RefCell::new(BTreeSet::new()));
    let found = Rc::clone(&params);
    let _: Result<_, Infallible> = rewrite_universe_levels(value, move |level| {
        found.borrow_mut().extend(level.params());
        Ok(level.clone())
    });
    Rc::try_unwrap(params)
        .expect("the universe collector releases its traversal closure")
        .into_inner()
}

/// Rewrite every nominal normal form of a declaration group's own members to denote the universe instance `universes`.
///
/// A declaration's signature, body, and registry telescopes are elaborated before its universe parameters exist: within its own group it is monomorphic, so the nominal forms of its own families carry no instance at all. Finalization mints the parameters, and every internal occurrence must then denote *that* instance rather than a freshly instantiated one — the concrete form of the rule that recursion is monomorphic inside a group. A member named inside its group is the group's own binder, which carries no instance, so a nominal normal form is the one occurrence that holds one: in its own universe vector.
///
/// The per-node rule is `Term::stamp_declaration_node`; this driver only carries it through the binders and telescopes an arbitrary [`Bound`] holds. An empty instance is the identity, so a monomorphic declaration pays a single comparison rather than a traversal.
pub fn stamp_declaration_instance<B: Bound>(
    value: &B,
    names: &BTreeSet<Global>,
    universes: &Universes,
) -> B {
    if names.is_empty() || universes.is_empty() {
        return value.clone();
    }
    let names = names.clone();
    let universes = universes.clone();
    let mut visit = Visit::restating_shared(Box::new(move |term| {
        term.stamp_declaration_node(&names, &universes)
    }));
    value.traverse(&mut visit)
}

// === Scope ===================================================================

/// What a scope remembers of one binder it closed over: its display hint, `None` where it was minted hintless, the place its term keeps of a binder (`P`, [`Shaped::Place`]: nothing for Core's term), and whether it binds a proof.
///
/// **Never a local's identity.** That is minted by the compilation that closed the scope, and a stored scope keeping it would carry a position into every compilation that restored it. A printer reopening the scope identifies the binder by where the render meets it and by this hint. What a term above Core keeps of a binder is kept beside the hint, under the same rule: a function of the declaration's own text, never a counter a compilation shares.
///
/// **`proof` is stated when the binder's declaration is published**, of the binder's final type: a proposition, or a function that ultimately answers one. Each checker states it for its own run, and the certifier states it again of every module it judges, so a stored scope says what the certifier stated. It is `false` until then and wherever nothing decided it. It is what the closed machine reads to leave a substituend as it was written, so a `false` that should be `true` costs a reduction and changes no reduct. Like the hint it is no part of a scope's identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Label<P = ()> {
    hint: Option<Symbol>,
    place: P,
    proof: bool,
}

/// A binder a scope closes over: the local the scope captures, and the place its label keeps of the binder ([`Shaped::Place`]). A [`Free`] is one for every term, at the place a binder nothing was kept of has, and a local paired with its place is one.
pub trait Labelled<P> {
    /// The local a scope closed over this binder captures.
    fn local(&self) -> Free;

    /// What the scope's label keeps of this binder.
    fn place(&self) -> P;
}

impl<P: Default> Labelled<P> for Free {
    fn local(&self) -> Free {
        *self
    }

    fn place(&self) -> P {
        P::default()
    }
}

impl<P: Copy> Labelled<P> for (Free, P) {
    fn local(&self) -> Free {
        self.0
    }

    fn place(&self) -> P {
        self.1
    }
}

impl<P: Copy> Label<P> {
    /// What a scope closing over `binder` remembers of it.
    fn of(binder: &impl Labelled<P>) -> Self {
        Label {
            hint: binder.local().hint_symbol(),
            place: binder.place(),
            proof: false,
        }
    }

    /// The same label rendering as `hint`.
    ///
    /// The empty hint is *no* hint, and restoring it as one is not the same thing. [`Telescope::labels`](crate::Telescope::labels) renders a hintless binder as `""` — the convention a positional field is compared under — so a rebuild that relabels from those labels would otherwise hand every unlabeled position a hint that is present but says nothing. A printer then reads "present" as "labeled" and a rename map disambiguates the shared spelling into `2`, `3`, turning `{Nat, Bool, Str}` into `{: Nat, 2: Bool, 3: Str}` in every report that names one.
    fn relabelled(&self, hint: &str) -> Self {
        Label {
            hint: (!hint.is_empty()).then(|| Symbol::new(hint)),
            ..*self
        }
    }

    /// The same label stating whether its binder binds a proof.
    fn proving(&self, proof: bool) -> Self {
        Label { proof, ..*self }
    }

    /// Whether this binder binds a proof, as its declaration stated when it was published; `false` for a binder nothing has decided.
    pub fn binds_proof(&self) -> bool {
        self.proof
    }

    /// The hint the binder was written with; `None` for a hintless one.
    pub fn hint(&self) -> Option<&'static str> {
        self.hint.map(|hint| hint.as_str())
    }

    /// The hint the binder was written with, as the symbol a local is minted from.
    pub fn hint_symbol(&self) -> Option<Symbol> {
        self.hint
    }

    /// What the scope's term keeps of the binder.
    pub fn place(&self) -> P {
        self.place
    }

    /// This label as a scope of a term keeping `place` of the binder holds it: its hint and its proof mark, at that place.
    pub fn placed<Q>(&self, place: Q) -> Label<Q> {
        Label {
            hint: self.hint,
            place,
            proof: self.proof,
        }
    }
}

/// A body abstracted over `A::arity()` binders, locally nameless: the body stores de Bruijn indices, while `labels` remembers a `Label` per binder it was closed over, for printing and for the hints later rebuilds re-mint from (`None` for a `constant` scope that never had binders written). Like a [`Term`]'s extent, `labels` is irrelevant to identity: `Eq`/`Hash` compare arity and body only, so scopes differing solely in binder labels are equal — term equality is α-equivalence. The one place binder *hints* are semantic rather than decoration — tuple-type fields, the target of `.label` resolution — reasserts them in its own node identity (see `TupleType` in `term.rs`). Built by `close` (which captures free occurrences of those identities) and eliminated by `open` (which substitutes terms for the indices). A [`Telescope`] and a block of `let`s hold their bodies in scopes too, and step a [`Visit`]'s depth along their own spines.
#[curios_archive::archived]
pub struct Scope<A: Arity, B = Term, P = ()> {
    arity: A,
    labels: Option<Vec<Label<P>>>,
    body: Box<B>,
}

impl<A: Arity, B, P: Copy + Default + PartialEq> Scope<A, B, P> {
    pub fn constant(arity: A, body: B) -> Self {
        Self {
            arity,
            labels: None,
            body: body.into(),
        }
    }

    /// Whether this scope binds under the names `other` binds under: what tells two texts apart where the two scopes are one as terms, since a scope's equality reads no label.
    pub fn spelled_as<C>(&self, other: &Scope<A, C, P>) -> bool {
        self.labels == other.labels
    }

    /// `body` under `binders`, each the local captured and the place this scope's label keeps of it ([`Labelled`]).
    pub fn close<'a, T: Shaped<Place = P>, N: Labelled<P> + 'a>(
        arity: A,
        binders: A::Params<'a, N>,
        body: B,
    ) -> Self
    where
        B: Bound<T>,
    {
        let binders = binders.as_ref();
        assert!(
            arity.arity() == binders.len(),
            "scope arity mismatch in `close`: expected {}, got {}",
            arity.arity(),
            binders.len()
        );

        Self {
            arity,
            labels: Some(binders.iter().map(|binder| Label::of(*binder)).collect()),
            body: captured(&body, binders).into(),
        }
    }

    /// Rebuild this scope with `f` applied to its body, preserving arity and binder names. The body keeps its de Bruijn structure, so `f` must be a transformation that does not disturb loose indices — e.g. zonking, which only replaces closed metavariable nodes by closed solutions, or a canonicalization, which replaces a node by a structurally equal one.
    ///
    /// Rewriting here rather than opening and re-closing is what keeps a term's memoized derivations: `open` and `close` each rebuild every node they touch, so the round trip discards all of them to arrive where this arrives without moving.
    pub fn map_body<C, Q: From<P>>(&self, f: impl FnOnce(&B) -> C) -> Scope<A, C, Q> {
        Scope {
            arity: self.arity,
            labels: self.labels.as_ref().map(|labels| {
                labels
                    .iter()
                    .map(|label| label.placed(Q::from(label.place())))
                    .collect()
            }),
            body: f(&self.body).into(),
        }
    }

    /// Fallible `Self::map_body`, for a rewrite that can reject its input.
    pub fn try_map_body<E>(&self, f: impl FnOnce(&B) -> Result<B, E>) -> Result<Self, E> {
        Ok(Self {
            arity: self.arity,
            labels: self.labels.clone(),
            body: f(&self.body)?.into(),
        })
    }

    pub fn open<'a, T: Shaped + 'a>(&self, terms: A::Params<'a, T>) -> B
    where
        B: Bound<T>,
    {
        assert!(
            self.arity() == terms.as_ref().len(),
            "scope arity mismatch in `open`: expected {}, got {}",
            self.arity(),
            terms.as_ref().len()
        );

        self.body.instantiate(terms.as_ref())
    }

    pub fn arity(&self) -> usize {
        self.arity.arity()
    }

    pub fn body(&self) -> &B {
        &self.body
    }

    /// What this scope remembers of the binder at position `index` (0 = first/outermost), for a printer reopening it.
    pub fn label(&self, index: usize) -> Option<&Label<P>> {
        self.labels.as_deref()?.get(index)
    }

    /// What the binder at position `index` was called where it was written — a rendering aid a rebuild carries onto the binder it re-mints, never a way to recognize which binder this is.
    pub fn hint(&self, index: usize) -> Option<&'static str> {
        self.label(index)?.hint()
    }

    /// Whether the binder at position `index` binds a proof, as its declaration stated when it was published: what the closed machine reads to bind a substituend as it was written.
    pub fn binds_proof(&self, index: usize) -> bool {
        self.label(index).is_some_and(Label::binds_proof)
    }

    /// This scope with each binder stating whether it binds a proof, one answer per binder in order; every binder keeps its hint, and the body is left as it is.
    pub fn with_proofs(self, proofs: &[bool]) -> Self {
        assert_eq!(
            proofs.len(),
            self.arity(),
            "one answer per binder of the scope"
        );
        let unlabelled = Label {
            hint: None,
            place: P::default(),
            proof: false,
        };
        let labels = proofs
            .iter()
            .enumerate()
            .map(|(index, proof)| self.label(index).unwrap_or(&unlabelled).proving(*proof))
            .collect();

        Self {
            arity: self.arity,
            labels: Some(labels),
            body: self.body,
        }
    }

    pub fn first_hint(&self) -> Option<&'static str> {
        self.hint(0)
    }

    pub fn second_hint(&self) -> Option<&'static str> {
        self.hint(1)
    }

    pub fn hint_iter(&self) -> impl Iterator<Item = Option<&'static str>> {
        (0..self.arity()).map(move |index| self.hint(index))
    }

    /// What this scope remembers of each binder in order, `None` where the scope was built without them (`constant`).
    pub fn label_iter(&self) -> impl Iterator<Item = Option<&Label<P>>> {
        (0..self.arity()).map(move |index| self.label(index))
    }
}

impl<A: Arity, B, P> Scope<A, B, P> {
    /// Whether the binder at position `index` (0 = first/outermost label) is referenced anywhere in the body: whether the loose index `index` occurs there ([`Shaped::has_loose`]).
    pub fn uses<T: Shaped>(&self, index: usize) -> bool
    where
        B: Bound<T>,
    {
        T::has_loose(&*self.body, index)
    }
}

impl<B, P: Copy> Scope<Many, B, P> {
    /// Prepend `binders` to the front of this scope, outermost first: `binders[0]` becomes index 0 and every existing binder shifts up by their count.
    ///
    /// Done by one direct `capture` on the body — free occurrences of the binders bind to the new leading indices while every existing bound index shifts past them — rather than an open/close round-trip through names, which would have to reopen inner binders into free occurrences and could not tell them from genuine outer references. Taking the whole list at once is what lets a block of `k` bindings prepend in one walk rather than `k`.
    pub fn prepend<T: Shaped<Place = P>, N: Labelled<P>>(&self, binders: &[&N]) -> Self
    where
        B: Bound<T>,
    {
        let labels = self.labels.as_ref().map(|labels| {
            binders
                .iter()
                .map(|binder| Label::of(*binder))
                .chain(labels.iter().copied())
                .collect()
        });

        Self {
            arity: Many(self.arity.arity() + binders.len()),
            labels,
            body: captured(&*self.body, binders).into(),
        }
    }
}

impl<A: Arity + fmt::Debug, B: fmt::Debug, P: fmt::Debug> fmt::Debug for Scope<A, B, P> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Scope")
            .field("arity", &self.arity)
            .field("labels", &self.labels)
            .field("body", &self.body)
            .finish()
    }
}

impl<T: Shaped, U: Shaped, A: Arity, B: Traverse<T, U>> Traverse<T, U> for Scope<A, B, T::Place> {
    type Into = Scope<A, B::Into, U::Place>;

    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> Scope<A, B::Into, U::Place> {
        visit.scope(self)
    }
}

/// A body under binders is a value as its body is, read at the depth its binders add: what a family's case is, its payload under the family's parameters ([`InductParam`](crate::InductParam)).
impl<T: Shaped, A: Arity + Eq + Hash + fmt::Debug, B: Bound<T>> Bound<T> for Scope<A, B, T::Place> {
    fn any_term(&self, pred: &mut dyn FnMut(&T) -> bool) -> bool {
        self.body.any_term(pred)
    }

    fn reach(&self) -> usize {
        self.body.reach().saturating_sub(self.arity.arity())
    }

    fn mentions(&self) -> Mentions {
        self.body.mentions()
    }

    fn has_metavar(&self) -> bool {
        self.body.has_metavar()
    }

    fn has_universe_meta(&self) -> bool {
        self.body.has_universe_meta()
    }
}

impl<A: Arity + Clone, B: Clone, P: Clone> Clone for Scope<A, B, P> {
    fn clone(&self) -> Self {
        Self {
            arity: self.arity,
            labels: self.labels.clone(),
            body: self.body.clone(),
        }
    }
}

impl<A: Arity + PartialEq, B: PartialEq, P> PartialEq for Scope<A, B, P> {
    fn eq(&self, other: &Self) -> bool {
        self.arity == other.arity && self.body == other.body
    }
}

impl<A: Arity + Eq, B: Eq, P> Eq for Scope<A, B, P> {}

impl<A: Arity + Hash, B: Hash, P> Hash for Scope<A, B, P> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.arity.hash(state);
        self.body.hash(state);
    }
}

// === Visit ===================================================================

/// What tells a node from another of its structure: the names its scopes bind under, in the order a traversal crosses them, what it is called where it is a free local, and the very nodes it holds.
///
/// A term's equality is α-equivalence and reads no label, so two nodes equal as terms may be two spellings; and it reads through a child to its structure, so two nodes equal as terms may hold two allocations of one child. Neither pair is one stored node. A free local's equality is its index, which a declaration counts from its own floor, so two declarations' locals equal as terms may be called two things, and a table that conses both stores each as it was called.
#[derive(Debug, Default, PartialEq, Eq, Hash)]
struct Spelling {
    labels: Vec<Option<Vec<Label>>>,
    children: Vec<usize>,
}

/// A hash-consing table, shared rather than owned so one canonicalization spans a whole module: two definitions that build the same type collapse onto one node only if they consult the same table.
///
/// **One node for each structure as it is spelled, and no position on any.** A node is adopted unless the table holds one of its structure, under the same binder names, called the same where it is a free local, over the very same children; children are canonical before their parent is asked for, so the test is one node deep. Up to α it would hand `pow(base: Nat, exp: Nat)` the node of `min(a: Nat, b: Nat)`, and every report of `pow`'s type would name `a` and `b`. A canonical node sits under no extent and holds its children under none, and a constraint holds no position ([`UniverseConstraint`](crate::UniverseConstraint)): a position is an occurrence's, a canonical node is every occurrence's, and what is consed says what it means and not where it was written, so a group built in hand and one a cabinet restored are consed alike.
#[derive(Debug, Clone, Default)]
pub struct Sharing {
    table: Rc<RefCell<HashSet<Adopted>>>,
    /// The canonical node of every input node met through this table, by the node's identity, with the node itself.
    ///
    /// **A node two definitions hold is walked once, whichever call meets it.** A visit's own memo lives for one call, and a module is canonicalized a term at a time, so a node shared between definitions — every node of a module restored from a consed image is one — would be rebuilt for each definition that reaches it and found in the table each time. The node is held beside its answer because an identity is an address: one freed while the table lives could be handed to another node, whose lookup would answer with the first one's.
    met: Rc<RefCell<HashMap<usize, (Term, Term)>>>,
}

/// A node a [`Sharing`] adopted, under the spelling it was adopted for: told apart from another by its hash, so a probe compares no node but the one it asks for.
type Adopted = Keyed<(Spelling, Term)>;

impl Sharing {
    pub fn new() -> Self {
        Self::default()
    }

    /// `value` with every term in it replaced by the canonical node of its spelling, under no extent.
    ///
    /// One `Sharing` must span every term canonicalized together: the duplication worth collapsing is overwhelmingly *between* definitions, so a table per term would collapse almost none of it.
    pub fn share<B: Bound>(&self, value: &B) -> B {
        value.traverse(&mut self.visit())
    }

    /// The visit [`Sharing::share`] walks a value with: what a holder of several values walks them all with ([`Item::traverse`](crate::Item::traverse)).
    pub fn visit(&self) -> Visit<'static> {
        Visit::sharing(self.clone())
    }

    /// Distinct nodes adopted so far — the census this pass is justified by.
    pub fn structures(&self) -> usize {
        self.table.borrow().len()
    }

    /// The canonical node for `fresh`, a node just built over canonical children: the one adopted under its spelling, or itself.
    fn adopt(&self, spelling: Spelling, fresh: Term) -> Term {
        let mut table = self.table.borrow_mut();
        let key = Keyed::new((spelling, fresh));
        match table.get(&key) {
            Some(adopted) => adopted.key().1.clone(),
            None => {
                let canonical = key.key().1.clone();
                table.insert(key);
                canonical
            }
        }
    }
}

/// The variable hook of a [`Visit`]: what replaces a variable, at the depth the walk stands at, or `None` where it stands. Borrowed, since a capture and an instantiation answer from what their caller holds.
type VariableRewrite<'f> = &'f mut (dyn FnMut(usize, &Var) -> Option<Subterm> + 'f);
/// A term-level pre-hook for [`Visit`]: `Some(replacement)` substitutes the whole node at the current depth.
type Rewrite = Box<dyn FnMut(usize, &Term) -> Option<Term>>;
/// What a node is restated as over its own children, or `None` where it stands: a hook for [`Visit`].
type Restate = Box<dyn FnMut(&Term) -> Option<Term>>;
/// A level-level hook for [`Visit`], asked at every level of a node that carries universe data. It reads no depth: only a top-level item binds a universe, so a parameter names one thing wherever it stands.
type LevelRewrite = Box<dyn FnMut(&Level) -> Level>;
/// A quality-level hook for [`Visit`], asked at every sort a level hook is asked at. It reads no depth: only a top-level item binds a quality, so a parameter names one thing wherever it stands.
type QualityRewrite = Box<dyn FnMut(&Quality) -> Quality>;

/// What a walk does with the qualities it meets.
enum Qualities {
    /// Each as it stands.
    Kept,
    /// Each through the hook: a solver's answers read in, a scan, or each parameter as the quality an instance or an assignment states for it.
    Rewritten(QualityRewrite),
}

/// The traversal driver threaded through [`Traverse::traverse`]: it owns the current binder depth (bumped and restored by [`Visitor::scope`] as scopes are crossed), the variable hook, and what the traversal does beyond rewriting variables (`Mode`).
///
/// **One type for every walk, its hooks behind pointers.** A walk reads every shape a term has, so it is much code, and one generic over a hook is compiled whole again for each closure, in each crate that writes one.
pub struct Visit<'f> {
    term_depth: usize,
    /// The variable hook, or `None` for a walk that leaves every variable as it is.
    variable: Option<VariableRewrite<'f>>,
    mode: Mode,
    memo: Memo,
    /// The spines this visit rewrote, where it remembers them, by their entries' version and the binder depth it stood at, each held beside its rewrite since a version is an address: every metavariable born under one scope shares that scope's spine, and a codomain holding an operator a parameter mints a metavariable each, so a capture of it would otherwise rewrite the one spine once for each.
    spines: HashMap<(usize, usize), (MetavarSpine, Option<MetavarSpine>)>,
}

/// What one node of [`Term::level_differences`]'s walk stood down: its children, its own levels, and its own sorts where the walk stands them down too, in traversal order.
pub struct MaskedLevels {
    pub children: Vec<Term>,
    pub levels: Vec<Level>,
    pub qualities: Vec<Quality>,
}

/// Whether a traversal remembers what it rebuilt, and under what key.
///
/// **Orthogonal to [`Mode`], and stated separately because it is.** Doubling variants — `Plain` beside `PlainSharedAtDepth`, `Rewriting` beside `RewritingShared` — would make a walk's memo a property of *which mode it picked* rather than a decision its author made, and a mode left without a memoized twin a `2^n` walk waiting to be found, as the machine's forced recursive call would be.
///
/// **The law.** Within one pass over an immutable DAG a node's answer is determined by the node and by whatever else the visit is parameterised on, so a revisit of the same key may be skipped. A reduct is a DAG whose *tree* expansion doubles per level — one substitution landing a term in two positions is enough — so a walk that rebuilds per occurrence is exponential in a term the node count, and therefore the unit budget, reads as linear.
///
/// **When it is legal.** [`Memo::ByNode`] needs the variable hook and the rewrite hook pure in the node; [`Memo::ByNodeAndDepth`] needs them pure in the node and the depth. Purity is not the whole condition: a hook with an *effect* may still memoize when the effect is idempotent — a set insert, a first-error latch — and may not when it is not. A hook that serves operands by position, or that pushes each node it meets into a `Vec`, answers differently per occurrence, and [`Memo::None`] is the only correct choice for it.
///
/// Every constructor takes one explicitly. There is no default, deliberately: neither defaulting direction is safe — a wrong `None` costs an exponent and a wrong memo costs a wrong answer.
///
/// **An extent is an occurrence's, not a node's.** It sits on the `Term` wrapper, and one node is shared under wrappers spanning different text — the elaborator's cache hands every occurrence of a subterm one node and stamps each with its own extent. An unmemoized rebuild keeps each occurrence's extent; a hit that handed back the stored rebuild as it was would give every later occurrence the first one's, so a diagnostic at the second occurrence of a shared subterm would point at the first. So an entry keeps the extent of the occurrence that filled it ([`Remembered`]), and a hit whose rebuild carries that extent — a rebuild, or a hook's answer placed by the occurrence it replaced — takes the asking occurrence's instead. A hook's own replacement, placed by something else, is handed back as it was, which is what rebuilding the occurrence would have produced.
enum Memo {
    /// Rebuild every occurrence. Correct for a hook whose answer depends on how many times it has run.
    None,
    /// Keyed on input node identity. Addresses are stable for the traversal because the caller's value holds every node alive.
    ByNode(HashMap<usize, Remembered>),
    /// [`Memo::ByNodeAndDepth`] for the nodes more than one owner holds, and nothing for the rest: `shift` and `instantiate` run at every β step over terms a few nodes large, where a table entry per node would cost more than the walk, and a node is met twice only where two owners hold it. Lean's kernel keeps the same rule in the `replace` its substitution and lifting go through — a cache of the shared subterms, by offset.
    SharedByNodeAndDepth(HashMap<(usize, usize), Remembered>),
    /// Keyed on input node identity *and* the binder depth, for a visit whose effect depends on the depth it runs at — `capture` is the case, where a depth-blind memo would hand a second occurrence the wrong indices.
    ByNodeAndDepth(HashMap<(usize, usize), Remembered>),
}

/// One memo entry: a node's rebuild, and the extent of the occurrence whose visit filled it — see [`Memo`] for why a hit needs the second.
struct Remembered {
    filled_at: Option<Extent>,
    rebuilt: Term,
}

impl Remembered {
    /// The rebuild as `at`'s own: placed anew when it carries the extent of the occurrence that filled it, as it was otherwise.
    fn for_occurrence(&self, at: &Term) -> Term {
        match self.rebuilt.extent() == self.filled_at {
            true => self.rebuilt.clone().occurring_at(at.extent()),
            false => self.rebuilt.clone(),
        }
    }
}

/// A memo keyed by node identity for a walk written by hand rather than driven by a [`Visit`] — the elaborator's strict zonk is one — under the visit memo's law and its extent rule: a hit whose rebuild carries the extent of the occurrence that filled it takes the asking occurrence's.
///
/// **It holds every key it was filled from**, where a visit's memo holds none. A visit keys only the nodes of the value it walks, which that value keeps alive; a hand-written walk may key a term it built itself, and a key freed while the memo lives is an address the allocator can hand to another node, whose lookup would then answer with the first one's rebuild.
#[derive(Default)]
pub struct NodeMemo {
    entries: HashMap<usize, (Term, Remembered)>,
}

impl NodeMemo {
    /// The rebuild remembered for `at`'s node, as `at`'s own.
    pub fn get(&self, at: &Term) -> Option<Term> {
        let (_, remembered) = self.entries.get(&at.identity())?;

        Some(remembered.for_occurrence(at))
    }

    /// Remember `rebuilt` as the rebuild of `at`'s node, filled by the occurrence `at`.
    pub fn put(&mut self, at: &Term, rebuilt: Term) {
        let remembered = Remembered {
            filled_at: at.extent(),
            rebuilt,
        };
        self.entries.insert(at.identity(), (at.clone(), remembered));
    }
}

/// What a visit leaves as it is, read off a term's reach and newest local alone ([`Visit::pass_over`]).
#[derive(Clone, Copy)]
pub enum PassOver {
    Nothing,
    /// A pruning visit's: whatever reaches no index past its depth.
    Within(usize),
    /// A capture's: whatever reaches no index past its depth and holds no local as new as its oldest binder.
    Older {
        depth: usize,
        oldest: u64,
    },
}

impl PassOver {
    pub fn passes(self, reach: usize, newest_local: Option<u64>) -> bool {
        match self {
            PassOver::Nothing => false,
            PassOver::Within(depth) => reach <= depth,
            PassOver::Older { depth, oldest } => {
                reach <= depth && newest_local.is_none_or(|newest| newest < oldest)
            }
        }
    }
}

/// What a traversal does beyond rewriting variables.
///
/// A closed set, stated as a sum rather than as independent fields — a `prune` flag, optional hooks, more flags — of which only the combinations below mean anything, and which every consumer would test one at a time to learn which combination it was looking at.
///
/// Naming the combinations makes adding one a change the compiler checks: every `match` below stops compiling until the new case has been decided. Closed on purpose — a traversal mode is compiler-internal vocabulary, and all of its construction sites live in this crate.
enum Mode {
    /// Skip subtrees whose `reach` proves no loose index can be touched.
    Pruning,
    /// A capture, the oldest of its binders at `oldest`: rebuild every node, rewriting variables only, and skip subtrees with no local as new as it and no loose index the capture would shift.
    Capturing { oldest: u64 },
    /// A term-level pre-hook substitutes whole nodes before descending. A substituted node is not descended into.
    Rewriting(Rewrite),
    /// A hook that states a node otherwise over the children it holds, which are then walked as any node's are. It is no walk that rewrites terms ([`Visit::rewrites_terms`]): the loop such a walk takes down a spine asks no node of the spine to be restated, so a spine is walked a node at a time.
    Restating(Restate),
    /// A level-level hook, visiting only nodes that carry universe data, and what the walk does with a quality beside it.
    RewritingLevels(LevelRewrite, Qualities),
    /// [`Mode::Masking`] that also stands every level of the node itself down to a sentinel, keeping what it removed: the children and the levels, in traversal order. Every node is visited, a ground `Type 0` included — a comparison that aligns levels by position has to see the one that carries no universe data. This is one node of [`Term::level_differences`]'s walk over a pair.
    ///
    /// `qualities` is `Some` for a walk that stands the node's sorts down beside its levels, keeping them in traversal order, and `None` for one that leaves them in the masked node, where two nodes apart in a sort compare apart.
    MaskingLevels {
        placeholder: Term,
        children: Vec<Term>,
        levels: Vec<Level>,
        qualities: Option<Vec<Quality>>,
    },
    /// [`Mode::MaskingLevels`] run backwards, its sorts left in the node: each child and each level of the node, in the order that mode stands them down in, takes the next of `children` and of `levels`, so a node masked once is rebuilt over parts of the caller's choosing ([`Term::generalized_levels`]).
    Filling {
        children: VecDeque<Term>,
        levels: VecDeque<Level>,
    },

    /// Hash-consing: every term comes back as the canonical node of its spelling. `crossed` holds, for each node being rebuilt, the labels of the scopes crossed so far beneath it and above its children. The table remembers each input node it has met ([`Sharing`]), which is what keeps the input's sharing as well as the output's, so the visit keeps no memo of its own.
    Sharing {
        table: Sharing,
        crossed: Vec<Vec<Option<Vec<Label>>>>,
    },
    /// Stand every child term down to `placeholder`, keeping the ones removed in `children`. Because a substituted node is never descended into, the rebuilt node carries this level's own payload and nothing below it — which is what lets [`Term`]'s equality compare one node at a time instead of recursing to the bottom of the term.
    ///
    /// The removed children and the node they came out of are produced by the same pass, so the two can never disagree about what a child is.
    Masking {
        placeholder: Term,
        children: Vec<Term>,
        /// The labels of the scopes the node itself binds through, for a comparison that reads them ([`Visit::masking_labels`]); `None` for one that does not, a term's own equality among them, which is what keeps a label's clone off its path.
        labels: Option<Vec<Option<Vec<Label>>>>,
    },
}

impl<'f> Visit<'f> {
    /// `capture`'s visit: memoized on node identity and binder depth together, since its effect depends on the depth and a depth-blind memo would hand a second occurrence the wrong indices — see [`Memo`] for when that is legal. `oldest` is the oldest binder being captured, which is what lets it pass over a subterm that holds only older locals.
    pub(crate) fn capturing(oldest: u64, variable: VariableRewrite<'f>) -> Self {
        Self {
            term_depth: 0,
            variable: Some(variable),
            mode: Mode::Capturing { oldest },
            memo: Memo::ByNodeAndDepth(HashMap::new()),
            spines: HashMap::new(),
        }
    }

    /// `shift`'s and `instantiate`'s visit: it lets a `Term::traverse` impl skip (and structurally share) subtrees the visit provably leaves unchanged. Only sound for index-monotonic visits whose effect depends solely on bound indices `>= depth` — i.e. `shift` and `instantiate`. Must NOT be used for `capture`, which rewrites free names.
    pub(crate) fn pruning(variable: VariableRewrite<'f>) -> Self {
        Self {
            term_depth: 0,
            variable: Some(variable),
            mode: Mode::Pruning,
            // `shift` and `instantiate` are pure in the node and the depth, and the read `Scope::uses` rides on them latches, so a depth-keyed memo is legal. A closed subterm never reaches it — `reach` answers that one first — so it is asked only over an *open* shared term: a body under its binders that holds one node twice, which each walked once per path without it.
            memo: Memo::SharedByNodeAndDepth(HashMap::new()),
            spines: HashMap::new(),
        }
    }

    /// A visit carrying a term-level rewrite hook fired at every [`Term::traverse`] entry, including terms that are the direct body of a scope or telescope terminal.
    pub fn rewriting(rewrite: Rewrite) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Rewriting(rewrite),
            // The unmemoized rewrite, for a hook whose answer differs per occurrence: one that serves operands by position, or pushes what it meets into a `Vec` — see [`Memo`].
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }

    /// Stand every child term down to `placeholder`, keeping what was removed for [`Visit::take_masked_children`]. One visit masks any number of nodes: the placeholder is built once, and the children are taken between nodes.
    pub fn masking(placeholder: Term) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Masking {
                placeholder,
                children: Vec::new(),
                labels: None,
            },
            // Masking never descends past one level, so there is nothing to revisit.
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }

    /// [`Visit::masking`], also keeping the labels of the scopes each node binds through for [`Visit::take_masked_labels`]: what a comparison of two texts reads, where a comparison of two terms does not.
    pub(crate) fn masking_labels(placeholder: Term) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Masking {
                placeholder,
                children: Vec::new(),
                labels: Some(Vec::new()),
            },
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }

    /// Like [`rewriting`](Self::rewriting), but memoized on node identity, so a structurally shared input stays shared in the output instead of being expanded into a tree.
    ///
    /// A rebuilt node is a fresh allocation, so an unmemoized rewrite of a DAG materializes its expansion: a chain whose every link names the link before it and what that one names costs O(n²) nodes rebuilt unshared, for n links — which then makes every later pass over the term quadratic too.
    ///
    /// Only sound when the hook is pure and depends on the node alone — not on binder depth, and not on how many times it has run. A memoized visit skips it, so a depth-sensitive rewrite would silently reuse a result computed at the wrong depth, and a stateful hook would see each shared node once rather than once per occurrence.
    pub fn rewriting_shared(rewrite: Rewrite) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Rewriting(rewrite),
            memo: Memo::ByNode(HashMap::new()),
            spines: HashMap::new(),
        }
    }

    /// [`Visit::rewriting_shared`], also asking `variable` of each variable the rewrite leaves standing, and of one that is an entry of a metavariable's spine, of which the rewrite is not asked. Sound under the same condition: `variable` answers for a variable whatever the depth, and alike however often it is asked.
    pub fn renaming_shared(variable: VariableRewrite<'f>, rewrite: Rewrite) -> Self {
        Self {
            variable: Some(variable),
            ..Self::rewriting_shared(rewrite)
        }
    }

    /// A walk that states each node `restate` answers for otherwise, over the children the node holds, and walks those as it walks any: one visit a node, however many of the nodes above it are restated.
    ///
    /// **`restate` hands back the node's own children**, which the value walked keeps alive while the memo keys by their addresses; one that puts another term in a node's place is [`Visit::rewriting_shared`]'s.
    fn restating_shared(restate: Restate) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Restating(restate),
            memo: Memo::ByNode(HashMap::new()),
            spines: HashMap::new(),
        }
    }

    /// A level hook at every level of every node that carries universe data, and what the walk does with a quality beside it, memoized on node identity and the binder depth: for hooks each a function of what it is handed, or whose effect is idempotent.
    fn rewriting_levels_shared(levels: LevelRewrite, qualities: Qualities) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::RewritingLevels(levels, qualities),
            memo: Memo::ByNodeAndDepth(HashMap::new()),
            spines: HashMap::new(),
        }
    }

    /// Like [`masking`](Self::masking), additionally standing the node's own levels down — see [`Mode::MaskingLevels`] — and its sorts beside them where `sorts` asks, for [`Visit::take_masked_levels`].
    pub(crate) fn masking_levels(placeholder: Term, sorts: bool) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::MaskingLevels {
                placeholder,
                children: Vec::new(),
                levels: Vec::new(),
                qualities: sorts.then(Vec::new),
            },
            // Masking never descends past one level, so there is nothing to revisit.
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }

    /// A visit that rebuilds one node over `children` and `levels`, in the order [`Visit::masking_levels`] takes them out of it — see [`Mode::Filling`].
    pub(crate) fn filling(children: Vec<Term>, levels: Vec<Level>) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Filling {
                children: children.into(),
                levels: levels.into(),
            },
            // Filling never descends past one level, as masking does not.
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }

    /// A hash-consing traversal: structure-preserving, every term coming back as the canonical node of its spelling.
    ///
    /// The rebuild is post-order — a node is built only after its children are traversed — so asking the table for the node just built canonicalizes bottom-up with no extra pass ([`Term::traverse`] takes a path of its own under this visit).
    pub(crate) fn sharing(table: Sharing) -> Self {
        Self {
            term_depth: 0,
            variable: None,
            mode: Mode::Sharing {
                table,
                crossed: Vec::new(),
            },
            memo: Memo::None,
            spines: HashMap::new(),
        }
    }
}

impl Visit<'_> {
    /// What a visit that stands terms down answers for `term`, which it never looks inside: a masking visit its placeholder, keeping `term` among the children it removed, and a filling one the next child it was handed. `None` for every other visit.
    pub(crate) fn stood_down(&mut self, term: &Term) -> Option<Term> {
        match &mut self.mode {
            Mode::Masking {
                placeholder,
                children,
                ..
            }
            | Mode::MaskingLevels {
                placeholder,
                children,
                ..
            } => {
                children.push(term.clone());
                Some(placeholder.clone())
            }
            Mode::Filling { children, .. } => Some(
                children
                    .pop_front()
                    .expect("a child for each one the mask stood down"),
            ),
            Mode::Pruning
            | Mode::Capturing { .. }
            | Mode::Rewriting(_)
            | Mode::Restating(_)
            | Mode::RewritingLevels(..)
            | Mode::Sharing { .. } => None,
        }
    }

    /// The node a rewriting visit's hook puts in `term`'s place, which is then not descended into. `None` where the hook leaves `term` to be looked inside, and for a visit with no such hook.
    pub(crate) fn rewrite_term(&mut self, term: &Term) -> Option<Term> {
        let term_depth = self.term_depth;
        match &mut self.mode {
            Mode::Rewriting(rewrite) => rewrite(term_depth, term),
            Mode::Pruning
            | Mode::Capturing { .. }
            | Mode::Restating(_)
            | Mode::RewritingLevels(..)
            | Mode::MaskingLevels { .. }
            | Mode::Filling { .. }
            | Mode::Sharing { .. }
            | Mode::Masking { .. } => None,
        }
    }

    /// `term` as a restating visit's hook states it, whose children are then walked. `None` where the hook leaves it as it stands, and for every other visit.
    pub(crate) fn restate(&mut self, term: &Term) -> Option<Term> {
        match &mut self.mode {
            Mode::Restating(restate) => restate(term),
            _ => None,
        }
    }

    /// The children `Mode::Masking` stood down, in traversal order, leaving the visit ready to mask another node.
    pub fn take_masked_children(&mut self) -> Vec<Term> {
        match &mut self.mode {
            Mode::Masking { children, .. } => mem::take(children),
            _ => unreachable!("only a masking visit stands children down"),
        }
    }

    /// The labels of the scopes crossed while masking, in traversal order, leaving the visit ready to mask another node: asked of a visit that keeps them alone ([`Visit::masking_labels`]).
    pub(crate) fn take_masked_labels(&mut self) -> Vec<Option<Vec<Label>>> {
        match &mut self.mode {
            Mode::Masking {
                labels: Some(labels),
                ..
            } => mem::take(labels),
            _ => unreachable!("only a visit masking labels keeps any"),
        }
    }

    /// What `Mode::MaskingLevels` stood down, leaving the visit ready for another node.
    pub(crate) fn take_masked_levels(&mut self) -> MaskedLevels {
        match &mut self.mode {
            Mode::MaskingLevels {
                children,
                levels,
                qualities,
                ..
            } => MaskedLevels {
                children: mem::take(children),
                levels: mem::take(levels),
                qualities: qualities.as_mut().map(mem::take).unwrap_or_default(),
            },
            _ => unreachable!("only a visit masking levels stands any down"),
        }
    }

    pub(crate) fn universes_only(&self) -> bool {
        matches!(self.mode, Mode::RewritingLevels(..))
    }

    pub(crate) fn memoizes(&self) -> bool {
        !matches!(self.memo, Memo::None)
    }

    /// Whether this visit remembers the rebuild of a node `owners` hold: every node for a table keyed on all of them, and only one more than a single owner holds for [`Memo::SharedByNodeAndDepth`].
    pub(crate) fn remembers(&self, owners: usize) -> bool {
        match self.memo {
            Memo::None => false,
            Memo::SharedByNodeAndDepth(_) => owners > 1,
            Memo::ByNode(_) | Memo::ByNodeAndDepth(_) => true,
        }
    }

    /// Whether this visit leaves `term` exactly as it is, which it may then hand back without a look inside: a pruning visit touches nothing below a term whose `reach` is within the depth it stands at, and a capture nothing in a term that besides holds no local as new as its oldest binder.
    pub(crate) fn passes_over(&self, term: &Term) -> bool {
        self.pass_over().passes(term.reach(), term.newest_local())
    }

    /// The rule [`Visit::passes_over`] reads, at the depth the visit stands at, as a value: what a spine asks of a run of its entries while the visit rewrites them.
    pub(crate) fn pass_over(&self) -> PassOver {
        match self.mode {
            Mode::Pruning => PassOver::Within(self.term_depth),
            Mode::Capturing { oldest } => PassOver::Older {
                depth: self.term_depth,
                oldest,
            },
            _ => PassOver::Nothing,
        }
    }

    /// The memoized rebuild of the input node at `key`, at the binder depth this visit currently stands at for the modes whose memo is depth-keyed, as the occurrence `at` would have it rebuilt — see [`Memo`] for its extent.
    pub(crate) fn memo_get(&self, key: usize, at: &Term) -> Option<Term> {
        let remembered = match &self.memo {
            Memo::None => None,
            Memo::ByNode(memo) => memo.get(&key),
            Memo::SharedByNodeAndDepth(memo) | Memo::ByNodeAndDepth(memo) => {
                memo.get(&(key, self.term_depth))
            }
        }?;

        Some(remembered.for_occurrence(at))
    }

    /// Whether this visit remembers the spines it rewrote: where it remembers every node it rebuilt, a capture among them, and not for [`Memo::SharedByNodeAndDepth`], whose `shift` and `instantiate` run at every β step over terms a few nodes large.
    fn remembers_spines(&self) -> bool {
        matches!(self.memo, Memo::ByNode(_) | Memo::ByNodeAndDepth(_))
    }

    /// The rewrite of `spine` this visit already made at the binder depth it stands at, where it remembers spines ([`Visit::remembers_spines`]): `Some(None)` for a spine it left as it stood.
    pub(crate) fn spine_get(&self, spine: &MetavarSpine) -> Option<Option<MetavarSpine>> {
        if !self.remembers_spines() {
            return None;
        }
        let (_, rewritten) = self.spines.get(&(spine.version(), self.term_depth))?;

        Some(rewritten.clone())
    }

    /// Remember `rewritten` as what this visit made of `spine` at the binder depth it stands at, where it remembers spines, under the same law as its memo of nodes: the visit is pure in the node and the depth, and one version of a spine is one list of entries.
    pub(crate) fn spine_put(&mut self, spine: &MetavarSpine, rewritten: Option<MetavarSpine>) {
        if self.remembers_spines() {
            self.spines.insert(
                (spine.version(), self.term_depth),
                (spine.clone(), rewritten),
            );
        }
    }

    /// Remember `rebuilt` as the rebuild of the input node at `key`, filled by the occurrence `at`.
    pub(crate) fn memo_put(&mut self, key: usize, at: &Term, rebuilt: Term) {
        let remembered = Remembered {
            filled_at: at.extent(),
            rebuilt,
        };
        match &mut self.memo {
            Memo::None => {}
            Memo::ByNode(memo) => {
                memo.insert(key, remembered);
            }
            Memo::SharedByNodeAndDepth(memo) | Memo::ByNodeAndDepth(memo) => {
                memo.insert((key, self.term_depth), remembered);
            }
        }
    }

    pub(crate) fn rewrites_terms(&self) -> bool {
        matches!(self.mode, Mode::Rewriting(_))
    }

    /// Whether this visit hash-conses: a term it meets comes back as the canonical node of its spelling.
    pub(crate) fn conses(&self) -> bool {
        matches!(self.mode, Mode::Sharing { .. })
    }

    /// Begin a node a consing visit is about to rebuild.
    pub(crate) fn begin_node(&mut self) {
        if let Mode::Sharing { crossed, .. } = &mut self.mode {
            crossed.push(Vec::new());
        }
    }

    /// The canonical node for `fresh`, the node begun last, built over the canonical `children` it holds.
    pub(crate) fn adopt(&mut self, fresh: Term, children: Vec<usize>) -> Term {
        let Mode::Sharing { table, crossed } = &mut self.mode else {
            unreachable!("only a consing visit adopts a node");
        };
        let labels = crossed.pop().expect("the node adopted was begun");

        table.adopt(Spelling { labels, children }, fresh)
    }

    /// A free local is being adopted: what `binder` is called is part of the spelling of its leaf, as the names a scope binds under are of the node that holds the scope.
    pub(crate) fn name(&mut self, binder: Free) {
        self.cross(&Some(vec![Label::of(&binder)]));
    }

    /// The canonical node of the input node `at`, where a consing visit's table has met it: handed to every occurrence as it is, since a canonical node sits under no extent and there is none to make an occurrence's own.
    pub(crate) fn met(&self, at: &Term) -> Option<Term> {
        let Mode::Sharing { table, .. } = &self.mode else {
            return None;
        };

        table
            .met
            .borrow()
            .get(&at.identity())
            .map(|(_, canonical)| canonical.clone())
    }

    /// Remember `canonical` as the canonical node of the input node `at`, for every later call through the visit's table.
    pub(crate) fn meet(&mut self, at: &Term, canonical: Term) {
        if let Mode::Sharing { table, .. } = &self.mode {
            table
                .met
                .borrow_mut()
                .insert(at.identity(), (at.clone(), canonical));
        }
    }
}

impl Visitor for Visit<'_> {
    fn term(&mut self, term: &Term) -> Term {
        term.visited(self)
    }

    /// What the variable hook answers for a variable at the current depth: nothing, for a visit without one.
    fn var(&mut self, var: &Var) -> Option<Subterm> {
        let variable = self.variable.as_deref_mut()?;

        variable(self.term_depth, var)
    }

    /// The spine is ordinary term content: visiting it is what keeps the delayed substitution aligned through `close`/`open`. Spines are wide (one entry per birth binder) and overwhelmingly identity (bare variables a visit does not touch), so an untouched entry is kept as it stands and an entirely untouched spine is the spine itself, identity and all.
    ///
    /// A run of entries the visit would leave as they are is passed over by what the spine keeps of it, as a term is by its scalars (`Visit::passes_over`): a capture of the binders just opened reads the entries holding them. The metavariables born under one scope share its spine, so a spine already rewritten at this depth is not rewritten again (`Visit::spine_get`).
    fn spine(&mut self, spine: &MetavarSpine) -> MetavarSpine {
        let rewritten = match self.spine_get(spine) {
            Some(remembered) => remembered,
            None => {
                let pass_over = self.pass_over();
                let rewritten = spine.rewritten(
                    |reach, newest_local| pass_over.passes(reach, newest_local),
                    |entry| match &**entry {
                        Subterm::Var(var) => self.var(var).map(Term::from),
                        _ => {
                            let rebuilt = self.term(entry);
                            (rebuilt != *entry).then_some(rebuilt)
                        }
                    },
                );
                self.spine_put(spine, rewritten.clone());
                rewritten
            }
        };
        rewritten.unwrap_or_else(|| spine.clone())
    }

    fn enter_scope(&mut self, amount: usize) {
        self.term_depth += amount;
    }

    /// Core's term keeps nothing of a binder.
    fn place(&mut self, (): ()) {}

    fn leave_scope(&mut self, amount: usize) {
        self.term_depth -= amount;
    }

    /// A scope is being crossed: its labels are part of the spelling of the node a consing visit is rebuilding, and of the node a visit that reads labels is masking.
    fn cross(&mut self, labels: &Option<Vec<Label>>) {
        match &mut self.mode {
            Mode::Sharing { crossed, .. } => {
                if let Some(node) = crossed.last_mut() {
                    node.push(labels.clone());
                }
            }
            Mode::Masking {
                labels: Some(read), ..
            } => read.push(labels.clone()),
            _ => {}
        }
    }

    fn level(&mut self, level: &Level) -> Level {
        match &mut self.mode {
            Mode::RewritingLevels(rewrite, _) => rewrite(level),
            Mode::MaskingLevels { levels, .. } => {
                levels.push(level.clone());
                Level::constant(1)
            }
            Mode::Filling { levels, .. } => levels
                .pop_front()
                .expect("a level for each one the mask stood down"),
            _ => level.clone(),
        }
    }

    /// A sort's quality through the walk's quality hook, where it has one, or stood down to a sentinel by a masking walk that keeps sorts (`Mode::MaskingLevels`); every other walk leaves a quality as it is.
    fn quality(&mut self, quality: &Quality) -> Quality {
        match &mut self.mode {
            Mode::RewritingLevels(_, Qualities::Rewritten(rewrite)) => rewrite(quality),
            Mode::MaskingLevels {
                qualities: Some(qualities),
                ..
            } => {
                qualities.push(*quality);
                Quality::Type
            }
            _ => *quality,
        }
    }
}

#[cfg(test)]
mod tests;
