//! The forms only lowering writes, each consumed by elaboration: what a lowered term's node holds where it is none of Core's shapes ([`Transient`]).
//!
//! Nothing here judges or reduces. Each is plain data over the terms it holds, walked by Core's walks as a shape is ([`Transient::traverse`]), and the binders a match's rows write are its bodies' own ([`Matrix`]).

use {
    crate::{ConceptMethod, Lowered, Matrix},
    curios_common::{InfixOp, Sign},
    curios_core::{
        Bound, Extent, Global, Keys, Shaped, SortForm, Traverse, UniverseRole, Visitor, WrittenSort,
    },
    curios_num::{Integer, Natural},
    std::{
        fmt,
        hash::{Hash, Hasher},
    },
};

/// An unresolved infix application `left <op> right`. Elaboration infers a shared operand type for the two sides and rebuilds the node as a concept method call, `a + b` as `Add/add(a, b)`, or, for `&&` and `||` at `Bool`, as a match on the first operand (`elaborate_infix`); the node never survives elaboration.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct LoweredInfix<T = Lowered> {
    pub op: InfixOp,
    pub left: T,
    pub right: T,
}

/// A polymorphic literal, resolved to a concrete carrier by `elaborate_num_lit` once the expected type is known (or defaulted by shape). Decimal literals are *not* `LoweredNumLit` — they parse straight to `Literal::Flt`.
///
/// The two spellings are one transient because they share the realization machinery, and an enum because they share nothing else: a numeral has a sign and no scalar constraint, a character has a scalar (Rust's `char` guarantees it) and no sign, and neither combination's absence is a convention — it is unrepresentable.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LoweredNumLit {
    /// A numeral: candidates `Nat`/`Bool`/`Byte`/`Int`/`Flt`, defaulting `Int` where it is signed and `Nat` where it is not.
    Number(Numeral),
    /// A character-spelled scalar value: candidates `Char` (the default), `Nat`, `Byte`, `Int`.
    Character(char),
}

/// A numeral as it is written: the natural it spells where no sign is written, and the integer where one is, `+` from zero up and `-` below. The written sign is the integer's own, so a negative zero is no numeral, and a numeral with a sign is an `Int`'s pattern where one without is a natural's.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Numeral {
    Natural(Natural),
    Integer(Integer),
}

impl Numeral {
    /// Each key of a dispatch as the numeral a program writes it as, beside its arm, in key order: unsigned for a natural's key and a byte's, and signed for an integer's.
    pub fn of_keys<T: Shaped>(keys: &Keys<T>) -> Vec<(Numeral, &T)> {
        match keys {
            Keys::Nat(keyed) => keyed
                .arms()
                .iter()
                .map(|(key, arm)| (Numeral::Natural(key.clone()), arm))
                .collect(),
            Keys::Int(keyed) => keyed
                .arms()
                .iter()
                .map(|(key, arm)| (Numeral::Integer(key.clone()), arm))
                .collect(),
            Keys::Byte(keyed) => keyed
                .arms()
                .iter()
                .map(|(key, arm)| (Numeral::Natural(Natural::from(u32::from(*key))), arm))
                .collect(),
        }
    }

    /// Whether a sign is written.
    pub fn is_signed(&self) -> bool {
        matches!(self, Numeral::Integer(_))
    }

    /// Whether the value is below zero, which only a signed numeral's is.
    pub fn is_negative(&self) -> bool {
        matches!(self, Numeral::Integer(integer) if *integer < Integer::from(0i32))
    }

    /// The value's distance from zero.
    pub fn magnitude(&self) -> Natural {
        match self {
            Numeral::Natural(natural) => natural.clone(),
            Numeral::Integer(integer) => integer.magnitude(),
        }
    }

    /// The sign as it is written: none, `+` for zero and up, and `-` below.
    pub fn sign(&self) -> Sign {
        match self {
            Numeral::Natural(_) => Sign::Unmarked,
            Numeral::Integer(_) if self.is_negative() => Sign::Negative,
            Numeral::Integer(_) => Sign::Positive,
        }
    }
}

/// A postfix `!` sequencing site, already hoisted by lowering: `action` is the sequenced description, `continuation` the rest of its region as an ordinary one-parameter function (domain a [`Transient::Hole`]). Consumed by `elaborate_bang`, which replaces it with the `/std/ops/Monad/bind` application — built at elaboration rather than by the lowerer, so the sequencing survives to the stage that can make type-directed decisions about it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Bang<T = Lowered> {
    pub action: T,
    pub continuation: T,
}

/// A term stated at a type: `term` is to inhabit `type_`. Lowering writes one where the source states a type beside a term with no binder between them — a struct literal's applied head, `Box(@Nat) { value = 1 }`, whose head is an application of the type former like any other and takes the marks one does. Consumed by `elaborate_ascribed`, which elaborates the type, checks the term against it and leaves the term.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Ascribed<T = Lowered> {
    pub term: T,
    pub type_: T,
}

/// A concept's method named by its path, `Show/show`: field `field` of the concept `concept`, read off the witness resolution finds. Consumed by `elaborate`, which writes it as the method's η-form at an instance of the concept's levels, `(@A, use w: Show(A), x) => w.show(x)` ([`method_spelling`](curios_core::method_spelling)), so a call of it is the projection off the witness the call fills: a method is its concept's field, and no definition stands between.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Method {
    pub concept: Global,
    pub field: String,
}

/// The method a registry slot names.
impl From<ConceptMethod> for Method {
    fn from(field: ConceptMethod) -> Self {
        Self {
            concept: Global::Authored(field.concept.qualifier()),
            field: field.field.to_string(),
        }
    }
}

/// A form only lowering writes, which elaboration consumes: born in `into_core`, eliminated by `elaborate`, and no node of Core's term, so no stage after elaboration is handed one. A metavariable is none of them: conversion parks on one and zonk consumes it, so it is Core's node, elaboration's own.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Transient<T: Shaped = Lowered> {
    /// An unresolved infix operator application; consumed by `elaborate_infix`.
    Infix(LoweredInfix<T>),
    /// A polymorphic numeric literal; consumed by `elaborate_num_lit`.
    NumLit(LoweredNumLit),
    /// A postfix `!` sequencing site; consumed by `elaborate_bang`.
    Bang(Bang<T>),
    /// A term stated at a type; consumed by `elaborate_ascribed`.
    Ascribed(Ascribed<T>),
    /// A witness body the compiler writes — the body position of a derived `satisfy C(T) { .. }`; consumed by `elaborate_derive`, which reads the concept application it is checked against and expands it or refuses. Carries nothing: the expected type is the whole of its input.
    Derive,
    /// A match as it is written; consumed by `elaborate_matrix`, which compiles its patterns into the single-level [`Match`](curios_core::Match) forms.
    Matrix(Matrix<T>),
    /// A declaration named as it is written, before an instance of it is chosen; consumed by `elaborate`, which writes it as an [`Instance`](curios_core::Instance) at the levels it chooses, none where the declaration is monomorphic.
    Name(Global),
    /// A concept's method named by its path; consumed by `elaborate` ([`Method`]).
    Method(Method),
    /// A projection by a label or a written place; consumed by `elaborate_proj`, which resolves it against the head's type into a [`Proj`](curios_core::Proj) of a slot.
    Proj(WrittenProj<T>),
    /// A tuple written with labels; consumed by `elaborate_tuple`, which checks them against the expected type's and rebuilds the [`Tuple`](curios_core::Tuple) without them.
    Tuple(WrittenTuple<T>),
    /// A structure's literal as it is written; consumed by `elaborate_struct`, which meets its entries with the declared fields and rebuilds the [`Struct`](curios_core::Struct) in full.
    Struct(WrittenStruct<T>),
    /// A hole lowering writes for what a program leaves out: an annotation, a lambda's domain, a match's goal. Consumed where its declaration's attempt opens, which mints its metavariable, one for each key.
    Hole(HoleKey),
    /// A goal `?`; consumed as [`Transient::Hole`] is, its metavariable one whose report says what elaboration found for it.
    Goal(HoleKey),
    /// A `Type`, `Prop` or `Sort` lowering wrote, or built for a declaration the compiler writes; consumed where its declaration's attempt opens, which mints its level, and a `Sort`'s quality, one for each key.
    Sort(LoweredSort),
}

/// Which hole of its declaration a [`Transient::Hole`] or [`Transient::Goal`] is, counted from zero for each declaration: every node lowering shares for one hole holds one key, so it is one metavariable however often elaboration meets it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub struct HoleKey(pub usize);

/// Which sort of its declaration a [`Transient::Sort`] is, counted from zero for each declaration in the order lowering wrote them: every lowering of one written text holds one key, so it is one level however many times its text is lowered.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub struct SortKey(pub usize);

/// A sort as lowering writes it, before elaboration mints what it stands at: which one it is, which of `Type`, `Prop` and `Sort` it is, how its level is finalized, and where it is written.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct LoweredSort {
    pub key: SortKey,
    pub form: SortForm,
    pub role: UniverseRole,
    /// Where it is written, none for one the lowering built.
    pub written: Option<SortPlace>,
}

impl LoweredSort {
    /// What a report says of where the sort was written, at `extent`, the place its node stands at: none for one the lowering built.
    pub fn written_sort(&self, extent: Option<Extent>) -> Option<WrittenSort> {
        self.written.map(|place| WrittenSort {
            extent,
            form: self.form,
            local: place == SortPlace::Local,
        })
    }
}

/// Which definition a sort is written in: a top-level one, or one local to another ([`WrittenSort::local`]). Where in the text is its node's place.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum SortPlace {
    TopLevel,
    Local,
}

impl<T: Shaped> Transient<T> {
    /// The direct child terms, for the structural walks that read a lowered term, a scope's body closed over its binders. Only a `Matrix`'s rows bind (`Bang`'s continuation is an ordinary `Func`, which carries its binder), so a walk that counts binders goes through `Bound`'s `traverse` or `reach` instead.
    pub fn subterms(&self) -> impl Iterator<Item = &T> {
        let none: [Option<&T>; 2] = [None, None];
        let (pair, terms, entries, matrix): (_, &[T], &[(StructEntry, T)], _) = match self {
            Transient::Infix(LoweredInfix { left, right, .. }) => {
                ([Some(left), Some(right)], &[], &[], None)
            }
            Transient::NumLit(_)
            | Transient::Derive
            | Transient::Name(_)
            | Transient::Method(_)
            | Transient::Hole(_)
            | Transient::Goal(_)
            | Transient::Sort(_) => (none, &[], &[], None),
            Transient::Bang(Bang {
                action,
                continuation,
            }) => ([Some(action), Some(continuation)], &[], &[], None),
            Transient::Ascribed(Ascribed { term, type_ }) => {
                ([Some(term), Some(type_)], &[], &[], None)
            }
            Transient::Matrix(matrix) => (none, &[], &[], Some(matrix)),
            Transient::Proj(WrittenProj { head, .. }) => ([Some(head), None], &[], &[], None),
            Transient::Tuple(WrittenTuple { fields, .. }) => (none, fields, &[], None),
            Transient::Struct(WrittenStruct {
                params,
                spread,
                entries,
                ..
            }) => ([spread.as_ref(), None], params, entries, None),
        };
        terms
            .iter()
            .chain(pair.into_iter().flatten())
            .chain(entries.iter().map(|(_, value)| value))
            .chain(matrix.into_iter().flat_map(Matrix::subterms))
    }

    /// How far this transient reaches past the binders above it: its children's reach, a matrix row's past its own binders.
    pub fn reach(&self) -> usize {
        match self {
            Transient::Matrix(matrix) => matrix.reach(),
            _ => self.subterms().map(Bound::reach).fold(0, usize::max),
        }
    }

    /// Rebuild this transient by `visit`, a matrix row's guards and body under their binders.
    pub fn traverse<U: Shaped, V: Visitor<T, U>>(&self, visit: &mut V) -> Transient<U>
    where
        T: Traverse<T, U, Into = U>,
    {
        match self {
            Transient::Infix(LoweredInfix { op, left, right }) => Transient::Infix(LoweredInfix {
                op: *op,
                left: visit.term(left),
                right: visit.term(right),
            }),
            Transient::NumLit(num_lit) => Transient::NumLit(num_lit.clone()),
            Transient::Derive => Transient::Derive,
            Transient::Name(name) => Transient::Name(*name),
            Transient::Method(method) => Transient::Method(method.clone()),
            Transient::Hole(key) => Transient::Hole(*key),
            Transient::Goal(key) => Transient::Goal(*key),
            Transient::Sort(sort) => Transient::Sort(sort.clone()),
            Transient::Bang(Bang {
                action,
                continuation,
            }) => Transient::Bang(Bang {
                action: visit.term(action),
                continuation: visit.term(continuation),
            }),
            Transient::Ascribed(Ascribed { term, type_ }) => Transient::Ascribed(Ascribed {
                term: visit.term(term),
                type_: visit.term(type_),
            }),
            Transient::Matrix(matrix) => Transient::Matrix(matrix.traverse(visit)),
            Transient::Proj(WrittenProj { head, field }) => Transient::Proj(WrittenProj {
                head: visit.term(head),
                field: field.clone(),
            }),
            Transient::Tuple(WrittenTuple { fields, names }) => Transient::Tuple(WrittenTuple {
                fields: fields.iter().map(|term| visit.term(term)).collect(),
                names: names.clone(),
            }),
            Transient::Struct(WrittenStruct {
                name,
                params,
                spread,
                entries,
            }) => Transient::Struct(WrittenStruct {
                name: *name,
                params: params.iter().map(|term| visit.term(term)).collect(),
                spread: spread.as_ref().map(|term| visit.term(term)),
                entries: entries
                    .iter()
                    .map(|(entry, value)| (entry.clone(), visit.term(value)))
                    .collect(),
            }),
        }
    }
}

/// A tuple as it is written with labels (`(status = 0, …)`), one per field and `None` where a field is written bare: what elaboration checks against the expected tuple type's labels, in place, before it rebuilds the [`Tuple`](curios_core::Tuple) without them. One written with no label is a [`Tuple`](curios_core::Tuple) already.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WrittenTuple<T = Lowered> {
    pub fields: Vec<T>,
    pub names: Vec<Option<String>>,
}

/// A field as an author writes it, which names no slot until elaboration resolves it against the head's type ([`WrittenProj`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WrittenField {
    /// The field the label names.
    Label(FieldLabel),
    /// A written `.N`, or a positional field of a pattern: a place among the plain fields, a hidden one taking none.
    Position(usize),
}

/// Where something a term writes — a field's label, a constructor's tag, a match row's pattern — was written, where the lowering wrote it: what elaboration records what it resolves a word to under, for a place's answer, or reports a row no value reaches at, and nothing the term means. Ignored by identity as a term's extent is, so two terms apart only in where their words were written are one, and none a compiler built holds one.
#[derive(Debug, Clone, Copy, Default)]
#[curios_archive::archived]
pub struct WrittenAt(pub Option<Extent>);

impl PartialEq for WrittenAt {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl Eq for WrittenAt {}

impl Hash for WrittenAt {
    fn hash<H: Hasher>(&self, _: &mut H) {}
}

/// A field's label as a term writes it — a projection's, a literal's entry's, a pattern's field's — with where it was written ([`WrittenAt`]): the label is what it means, and two labels spelled alike are one.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct FieldLabel {
    pub text: String,
    pub at: WrittenAt,
}

impl FieldLabel {
    pub fn as_str(&self) -> &str {
        &self.text
    }
}

impl std::ops::Deref for FieldLabel {
    type Target = str;

    fn deref(&self) -> &str {
        &self.text
    }
}

impl fmt::Display for FieldLabel {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.text)
    }
}

impl PartialEq<str> for FieldLabel {
    fn eq(&self, other: &str) -> bool {
        self.text == other
    }
}

impl PartialEq<&str> for FieldLabel {
    fn eq(&self, other: &&str) -> bool {
        self.text == *other
    }
}

/// A label the compiler spells, which was written nowhere.
impl From<&str> for FieldLabel {
    fn from(text: &str) -> Self {
        Self::from(text.to_string())
    }
}

/// A label the compiler spells, which was written nowhere.
impl From<String> for FieldLabel {
    fn from(text: String) -> Self {
        Self {
            text,
            at: WrittenAt::default(),
        }
    }
}

/// A projection as it is written, by a label or a place ([`WrittenField`]): what elaboration resolves against the head's type and rebuilds as a [`Proj`](curios_core::Proj) of a slot.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WrittenProj<T = Lowered> {
    pub head: T,
    pub field: WrittenField,
}

/// What an entry of a structure's literal or of its pattern says of the field it is written for.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum EntryLabel {
    /// `label = value`: the field the label names.
    Stated(FieldLabel),
    /// `label` alone: the field of that name, as `label = label` is, or what the one plain field of a structure holds where that field has no name. Elaboration tells the two apart, where the declaration is read.
    Bare(FieldLabel),
    /// A value or a pattern alone that is no name.
    Absent,
}

impl EntryLabel {
    /// The label the entry names a field by, however it is written.
    pub fn named(&self) -> Option<&FieldLabel> {
        match self {
            EntryLabel::Stated(label) | EntryLabel::Bare(label) => Some(label),
            EntryLabel::Absent => None,
        }
    }

    /// The label the entry is printed under where its value or its pattern prints as the name `printed` alone, or as none: a bare name stays one while it prints as itself, and is written `label = name` where its binder is printed under another, which alone would name another field. Where the entry is for a field that has no name, `unnamed`, a bare name is what the field holds and no label.
    pub fn beside(&self, printed: Option<&str>, unnamed: bool) -> Option<&FieldLabel> {
        match self {
            EntryLabel::Bare(label) if unnamed || printed == Some(label.as_str()) => None,
            _ => self.named(),
        }
    }

    /// The label written ahead of a `=`, which stands for the field and for nothing else.
    pub fn stated(&self) -> Option<&FieldLabel> {
        match self {
            EntryLabel::Stated(label) => Some(label),
            EntryLabel::Bare(_) | EntryLabel::Absent => None,
        }
    }
}

/// How a structure literal's entry is written ([`WrittenStruct`]): a plain field, an `@` field under its mark, or an explicit `use <term>` fill that pairs with the concept's next `use`-marked field position.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum StructEntry {
    Field(EntryLabel),
    Use,
    Implicit(EntryLabel),
}

/// A structure's literal as it is written: its head, which states no levels, a `..base` spread that copies every field the entries leave unwritten, held apart so it stands first by construction, and its entries, each with the value it writes. Elaboration chooses the head's levels, meets each entry with the field it names, pairs `use` entries with the concept's `use`-marked positions, leaves an unwritten hidden field to inference or resolution, and rebuilds the [`Struct`](curios_core::Struct) in full.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WrittenStruct<T = Lowered> {
    pub name: Global,
    pub params: Vec<T>,
    pub spread: Option<T>,
    pub entries: Vec<(StructEntry, T)>,
}
