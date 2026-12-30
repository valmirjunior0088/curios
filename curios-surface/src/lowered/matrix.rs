//! A match as it is written: the form lowering hands elaboration before a pattern is compiled.
//!
//! Nothing here judges, reduces or binds. A [`Matrix`] is plain data over terms — its scrutinee, its rows' guards and their bodies — and a row's binders are its body's own: the body is a scope over them, as an `induct` case's arm is over its payloads, and each guard a scope over the binders written before it, so no walk of Core learns a binder from a pattern. A binder has no type written: the scrutinee's gives it one where the pattern is compiled, and a bind guard's the value's. A [`LoweredPattern`] says where each of those binders stands, counted in the order the pattern writes them, and a bind guard's pattern after them.

use {
    crate::{EntryLabel, FieldLabel, Lowered, LoweredNumLit, WrittenAt},
    curios_common::{Plicity, recurse},
    curios_core::{Atom, Bound, Global, Many, Mention, Scope, Shaped, Traverse, Visitor},
    curios_num::Natural,
    std::{collections::BTreeSet, hash, iter, mem, ops::Deref},
};

/// A match before its patterns are compiled: the scrutinee and the arms in the order they are written. A match with no head is a match over `()` whose rows write `_`. Consumed by `elaborate_matrix`, which compiles the patterns into the single-level [`Match`](curios_core::Match) forms every later stage reads; the node never survives elaboration.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Matrix<T: Shaped = Lowered> {
    pub head: T,
    pub arms: Vec<Arm<T>>,
}

impl<T: Shaped> Matrix<T> {
    /// The direct child terms, each scope's body closed over its binders: the scrutinee, and each row's guards and body. For the walks that read a body as it stands under its binders; one that counts them goes through `Bound`'s `traverse` or `reach` instead.
    pub fn subterms(&self) -> impl Iterator<Item = &T> {
        iter::once(&self.head).chain(self.rows().flat_map(|row| {
            row.guards
                .iter()
                .map(|guard| guard.scope().body())
                .chain(iter::once(row.body.body()))
        }))
    }

    /// The one row of a match that has no other, which is what every value of the scrutinee is answered by: a `let` that takes a pattern is written as one.
    pub fn sole_row(&self) -> Option<&Row<T>> {
        let mut rows = self.rows();

        rows.next().filter(|_| rows.next().is_none())
    }

    /// Every arm's rows, arm after arm.
    pub fn rows(&self) -> impl Iterator<Item = &Row<T>> {
        self.arms.iter().flat_map(|arm| &arm.alternatives)
    }

    /// This matrix rebuilt by `visit`, each row's guards and body under their binders, its patterns as they stand.
    pub(crate) fn traverse<U: Shaped, V: Visitor<T, U>>(&self, visit: &mut V) -> Matrix<U>
    where
        T: Traverse<T, U, Into = U>,
    {
        Matrix {
            head: visit.term(&self.head),
            arms: self
                .arms
                .iter()
                .map(|arm| Arm {
                    alternatives: arm
                        .alternatives
                        .iter()
                        .map(|row| row.traverse(visit))
                        .collect(),
                })
                .collect(),
        }
    }

    /// How far the matrix reaches past the binders above it: its scrutinee's reach, and each row's past its own binders.
    pub(crate) fn reach(&self) -> usize {
        self.rows()
            .map(Row::reach)
            .fold(self.head.reach(), usize::max)
    }
}

/// One arm of a [`Matrix`]: a row for each alternative it writes, in the order it writes them. Each row's body is the arm's body lowered under that alternative's names, so each is typed apart, under its own cases, with the metavariables its own lowering minted.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Arm<T: Shaped = Lowered> {
    pub alternatives: Vec<Row<T>>,
}

/// One alternative of an [`Arm`]: its pattern, the arm's guards, and the arm's body under the binders the pattern writes and then those its bind guards write, in the order they are written, and where the pattern is written.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Row<T: Shaped = Lowered> {
    pattern: LoweredPattern,
    guards: Vec<LoweredGuard<T>>,
    body: Scope<Many, T, T::Place>,
    at: WrittenAt,
    /// Whether this is no row an arm writes, but what a bind guard's pattern leaves ([`Row::left_by_a_guard`]).
    left: bool,
}

impl<T: Shaped> Row<T> {
    /// The one construction door: each guard under the binders written before it and the body under all of them, asserted here rather than at every reader.
    pub fn new(
        pattern: LoweredPattern,
        guards: Vec<LoweredGuard<T>>,
        body: Scope<Many, T, T::Place>,
        at: WrittenAt,
    ) -> Self {
        let mut written = pattern.binders();
        for guard in &guards {
            assert_eq!(
                guard.scope().arity(),
                written,
                "a guard is under the binders written before it"
            );
            written += guard.binders();
        }
        assert_eq!(
            body.arity(),
            written,
            "a row's body is under every binder it writes"
        );

        Self {
            pattern,
            guards,
            body,
            at,
            left: false,
        }
    }

    /// The row the values a bind guard's pattern leaves are taken by, in the match elaboration makes of the guard: a `_` no program writes, over what the guard's failure takes, placed where the guard's pattern is.
    pub fn left_by_a_guard(failed: T, at: WrittenAt) -> Self {
        Self {
            left: true,
            ..Self::new(
                LoweredPattern::WILDCARD,
                Vec::new(),
                Scope::constant(Many(0), failed),
                at,
            )
        }
    }

    /// Whether this is the row of what a bind guard's pattern leaves ([`Row::left_by_a_guard`]): where no value reaches it, the pattern cannot fail.
    pub fn is_left_by_a_guard(&self) -> bool {
        self.left
    }

    pub fn pattern(&self) -> &LoweredPattern {
        &self.pattern
    }

    /// The guards the arm writes after its patterns, in the order they are written: the row is taken where its pattern matches and each passes.
    pub fn guards(&self) -> &[LoweredGuard<T>] {
        &self.guards
    }

    /// The body, under every binder the row writes.
    pub fn body(&self) -> &Scope<Many, T, T::Place> {
        &self.body
    }

    /// Where the pattern is written, which is where a row no value reaches is reported.
    pub fn at(&self) -> WrittenAt {
        self.at
    }

    /// How many binders the row writes: its pattern's, then each bind guard's.
    pub fn binders(&self) -> usize {
        self.body.arity()
    }

    /// This row with its body mapped under its binders, its pattern and guards as they stand.
    pub fn map_body(&self, f: impl FnOnce(&T) -> T) -> Row<T> {
        Row {
            body: self.body.map_body(f),
            ..self.clone()
        }
    }

    /// This row with each guard's scope and its body rebuilt by `visit`, entering each one's binders.
    fn traverse<U: Shaped, V: Visitor<T, U>>(&self, visit: &mut V) -> Row<U>
    where
        T: Traverse<T, U, Into = U>,
    {
        Row {
            pattern: self.pattern.clone(),
            guards: self
                .guards
                .iter()
                .map(|guard| guard.traverse(visit))
                .collect(),
            body: visit.scope(&self.body),
            at: self.at,
            left: self.left,
        }
    }

    /// The reach of the row past its own binders.
    fn reach(&self) -> usize {
        self.guards
            .iter()
            .map(|guard| guard.scope().reach())
            .fold(self.body.reach(), usize::max)
    }
}

/// A guard an arm writes after its patterns, each under the binders written before it: the row's pattern's, then those of the bind guards before it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LoweredGuard<T: Shaped = Lowered> {
    /// A `Bool`, which passes where it is `true`.
    Holds(Scope<Many, T, T::Place>),
    /// A value matched against a pattern, which passes where it matches; the pattern's binders follow the ones written before it.
    Binds {
        pattern: LoweredPattern,
        value: Scope<Many, T, T::Place>,
        /// Where the pattern is written, which is where one that cannot fail is refused.
        at: WrittenAt,
    },
}

impl<T: Shaped> LoweredGuard<T> {
    /// What the guard tests, under the binders written before it: its condition, or the value its pattern matches.
    pub fn scope(&self) -> &Scope<Many, T, T::Place> {
        match self {
            LoweredGuard::Holds(condition) => condition,
            LoweredGuard::Binds { value, .. } => value,
        }
    }

    /// How many binders the guard writes.
    pub fn binders(&self) -> usize {
        match self {
            LoweredGuard::Holds(_) => 0,
            LoweredGuard::Binds { pattern, .. } => pattern.binders(),
        }
    }

    fn traverse<U: Shaped, V: Visitor<T, U>>(&self, visit: &mut V) -> LoweredGuard<U>
    where
        T: Traverse<T, U, Into = U>,
    {
        match self {
            LoweredGuard::Holds(condition) => LoweredGuard::Holds(visit.scope(condition)),
            LoweredGuard::Binds { pattern, value, at } => LoweredGuard::Binds {
                pattern: pattern.clone(),
                value: visit.scope(value),
                at: *at,
            },
        }
    }
}

/// A match arm's pattern as it is written. A constructor is the tag it is spelled by, since the scrutinee's type supplies its namespace, and a binder is a place among its row's binders: a pattern's binders are counted left to right, a successor's predecessor, a run's elements and then its rest. A `_` is a wildcard and no binder, so a row binds nothing for it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LoweredPattern {
    /// A name, a place among its row's binders.
    Binder,
    /// `_`, which takes nothing apart and binds nothing: no place among its row's binders stands for it. Where the lowering wrote it, it holds its place among its declaration's written binders ([`WrittenPlace`]).
    Wildcard(WrittenPlace),
    /// A constructor over one pattern for each payload it writes, each under the mark it is written under, its tag where it was written ([`WrittenAt`]).
    Variant {
        tag: Atom,
        at: WrittenAt,
        #[archived_recursive]
        args: Vec<(Plicity, Subpattern)>,
    },
    /// A tuple pattern, each field under the label it is written with.
    Tuple(#[archived_recursive] Vec<(Option<FieldLabel>, Subpattern)>),
    /// A struct pattern: the head it is written with, which a report prints, the structure that head resolved to, or the binder it lowered to where it names none, and each field under the mark it is written with and what it says of the field it reads.
    Struct {
        head: String,
        structure: Mention,
        #[archived_recursive]
        fields: Vec<(Plicity, EntryLabel, Subpattern)>,
    },
    Bool(bool),
    /// `predecessor + step`, `step` successors over the predecessor: one at least, since `p + 0` is the binder `p`, which the parser and Curios/Core's reader refuse to spell this way.
    Succ {
        predecessor: LoweredSlot,
        step: Natural,
    },
    /// A literal, a numeral with its sign or a character, as the term it spells is held: realized at its column's type as that term is at its expected one, so its key is what the column's carrier makes of it.
    Literal(LoweredNumLit),
    /// A string literal, which takes a `Str` apart by its bytes.
    Str(String),
    /// A run over a list: `[]`, `[a, b]` or `[a, b, ..rest]`.
    List(#[archived_recursive] LoweredElements),
    /// A run over a packed sequence: `0x[]`, `0x[a, b]` or `0x[a, b, ..rest]`.
    Bytes(#[archived_recursive] LoweredElements),
}

/// A pattern where it stands in another. A pattern is a tree as deep as its text nests, so its copy, its comparison, its hash and its release each pass here at each level and take their room inside [`recurse`]. Its archive's walks take theirs at the fields marked `#[archived_recursive]`.
#[derive(Debug, Eq)]
#[curios_archive::archived]
pub struct Subpattern(LoweredPattern);

impl From<LoweredPattern> for Subpattern {
    fn from(pattern: LoweredPattern) -> Self {
        Self(pattern)
    }
}

impl Deref for Subpattern {
    type Target = LoweredPattern;

    fn deref(&self) -> &LoweredPattern {
        &self.0
    }
}

impl Clone for Subpattern {
    fn clone(&self) -> Self {
        recurse(|| Self(self.0.clone()))
    }
}

impl PartialEq for Subpattern {
    fn eq(&self, other: &Self) -> bool {
        recurse(|| self.0 == other.0)
    }
}

impl hash::Hash for Subpattern {
    fn hash<H: hash::Hasher>(&self, state: &mut H) {
        recurse(|| hash::Hash::hash(&self.0, state));
    }
}

/// The pattern is taken out and freed inside the bracket, a `_` left in its place.
impl Drop for Subpattern {
    fn drop(&mut self) {
        // A pattern holding none frees nothing deep, so it takes no bracket, which on a thread short of the reserve maps a segment; the `_` left behind is one.
        if matches!(
            self.0,
            LoweredPattern::Binder
                | LoweredPattern::Wildcard(_)
                | LoweredPattern::Bool(_)
                | LoweredPattern::Succ { .. }
                | LoweredPattern::Literal(_)
                | LoweredPattern::Str(_)
        ) {
            return;
        }

        let pattern = mem::replace(&mut self.0, LoweredPattern::WILDCARD);
        recurse(|| drop(pattern));
    }
}

/// A sequence pattern's elements as the literal that builds the value writes them, each a pattern at the element's type, taken from the front. An open run writes one element at least: one of none would be the binder its rest is, so it has no node.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LoweredElements {
    /// `[]` or `[a, b]`: a sequence of exactly these elements.
    Closed(#[archived_recursive] Vec<Subpattern>),
    /// `[a, b, ..rest]`: a sequence these elements begin, and what follows them, which its rest binds.
    Open {
        #[archived_recursive]
        first: Box<Subpattern>,
        #[archived_recursive]
        then: Vec<Subpattern>,
        rest: LoweredSlot,
    },
}

/// How a run ends once its elements are read: with nothing after them, or with its rest.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ending {
    Closed,
    Open(LoweredSlot),
}

impl LoweredElements {
    /// The first element and what follows it, the elements after it and how the run ends; nothing for `[]`.
    pub fn split(&self) -> Option<(&LoweredPattern, &[Subpattern], Ending)> {
        match self {
            LoweredElements::Closed(elements) => elements
                .split_first()
                .map(|(first, then)| (&**first, then, Ending::Closed)),
            LoweredElements::Open { first, then, rest } => Some((first, then, Ending::Open(*rest))),
        }
    }

    /// Every element, in the order the run writes them.
    pub fn elements(&self) -> impl Iterator<Item = &LoweredPattern> {
        let (first, then) = match self {
            LoweredElements::Closed(elements) => (None, elements.as_slice()),
            LoweredElements::Open { first, then, .. } => (Some(&**first), then.as_slice()),
        };

        first.into_iter().chain(then).map(|element| &**element)
    }

    /// The rest, where the run is open.
    pub fn rest(&self) -> Option<LoweredSlot> {
        match self {
            LoweredElements::Closed(_) => None,
            LoweredElements::Open { rest, .. } => Some(*rest),
        }
    }

    /// How many binders the run writes: its elements', then its rest's.
    pub fn binders(&self) -> usize {
        self.elements().map(LoweredPattern::binders).sum::<usize>()
            + self.rest().map_or(0, LoweredSlot::binders)
    }
}

/// A part a successor's case or an open run always holds, its predecessor or its rest, as a pattern writes it: a name, a place among its row's binders, or `_`, which binds nothing.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LoweredSlot {
    Binder,
    Wildcard,
}

impl LoweredSlot {
    /// How many binders it writes.
    pub fn binders(self) -> usize {
        match self {
            LoweredSlot::Binder => 1,
            LoweredSlot::Wildcard => 0,
        }
    }
}

/// Where a written binder or a written `_` sits among its declaration's written binders, where the lowering wrote one: what a lowered scope's label keeps of the binder it was closed over ([`Lowered`]'s `Shaped::Place`), which elaboration reads off the label it opens, and what elaboration records the class of a pattern's `_` under, for a lint to read. It is nothing a term or a pattern means: ignored by identity, so two terms apart only in where their binders and wildcards were written are one, and none a compiler built holds one.
#[derive(Debug, Clone, Copy, Default)]
#[curios_archive::archived]
pub struct WrittenPlace(pub Option<u32>);

/// A binder of Core's term, of which nothing is kept, is one no lowering wrote.
impl From<()> for WrittenPlace {
    fn from((): ()) -> Self {
        WrittenPlace(None)
    }
}

impl PartialEq for WrittenPlace {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl Eq for WrittenPlace {}

impl hash::Hash for WrittenPlace {
    fn hash<H: hash::Hasher>(&self, _: &mut H) {}
}

impl LoweredPattern {
    /// A `_` no written one stands for: what a compiler builds.
    pub const WILDCARD: LoweredPattern = LoweredPattern::Wildcard(WrittenPlace(None));

    /// The structures the pattern's struct patterns name, added to `structures`.
    pub fn structures(&self, structures: &mut BTreeSet<Global>) {
        recurse(|| match self {
            LoweredPattern::Binder
            | LoweredPattern::Wildcard(_)
            | LoweredPattern::Bool(_)
            | LoweredPattern::Literal(_)
            | LoweredPattern::Str(_)
            | LoweredPattern::Succ { .. } => {}
            LoweredPattern::Variant { args, .. } => {
                for (_, arg) in args {
                    arg.structures(structures);
                }
            }
            LoweredPattern::Tuple(fields) => {
                for (_, field) in fields {
                    field.structures(structures);
                }
            }
            LoweredPattern::Struct {
                structure, fields, ..
            } => {
                if let Mention::Declaration(name) = structure {
                    structures.insert(*name);
                }
                for (_, _, field) in fields {
                    field.structures(structures);
                }
            }
            LoweredPattern::List(elements) | LoweredPattern::Bytes(elements) => match elements {
                LoweredElements::Closed(elements) => {
                    for element in elements {
                        element.structures(structures);
                    }
                }
                LoweredElements::Open { first, then, .. } => {
                    first.structures(structures);
                    for element in then {
                        element.structures(structures);
                    }
                }
            },
        })
    }

    /// How many binders the pattern writes.
    pub fn binders(&self) -> usize {
        recurse(|| match self {
            LoweredPattern::Binder => 1,
            LoweredPattern::Wildcard(_) => 0,
            LoweredPattern::Variant { args, .. } => args.iter().map(|(_, arg)| arg.binders()).sum(),
            LoweredPattern::Tuple(fields) => fields.iter().map(|(_, field)| field.binders()).sum(),
            LoweredPattern::Struct { fields, .. } => {
                fields.iter().map(|(_, _, field)| field.binders()).sum()
            }
            LoweredPattern::Bool(_) | LoweredPattern::Literal(_) | LoweredPattern::Str(_) => 0,
            LoweredPattern::Succ { predecessor, .. } => predecessor.binders(),
            LoweredPattern::List(elements) | LoweredPattern::Bytes(elements) => elements.binders(),
        })
    }
}
