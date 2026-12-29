//! A written site no written name reads: one value, recorded by the lowering, the one stage that resolves every written name, and read by elaboration, which decides the binder lints from it beside what the proofs it writes read, as an [`Unresolved`](crate::Unresolved) is made by the one stage and reported by the other.
//!
//! **Each declaration's own** (`curios-surface`'s `Mints::unread`): a written binder's place means something within its declaration alone, so the lowering hands each declaration's sites beside what it minted, and a declaration a recompile keeps keeps them with what it minted.
//!
//! **A site stands in a text of its unit, as a lowered term's position does** ([`Extent`]): in the declaration it is written in. So a site holds no source, and one a recompile keeps is placed in the text its file is read as now.

use {
    crate::{Extent, Global},
    curios_common::Class,
    std::collections::BTreeMap,
};

/// One written site no written name reads, with where it stands among its unit's texts: `None` for one written nowhere, as a name the compiler spelled is.
#[derive(Debug, Clone, PartialEq)]
#[curios_archive::archived]
pub enum Unread {
    /// A written binder nothing referenced, standing at its word: what a proof the elaborator writes may still read, by `binder`.
    Binder {
        name: String,
        at: Option<Extent>,
        binder: WrittenBinder,
        /// Whether it is a structure pattern's whole entry, the name standing for the field's label too: `_` is no label, so the entry is left out.
        field: bool,
    },
    /// A written `_`, standing at it: a slot no written name reads, which a proof the elaborator writes may still read, by `binder`, and which binds what its class says.
    Wildcard {
        at: Option<Extent>,
        binder: WrittenBinder,
        /// Whether it stands in the pattern of one of several alternatives of an arm, each of which binds the names the others do: a name goes in its place only where every one of them binds it.
        alternative: bool,
        /// Whether it stands in a type, a function type or a type's declaration, where `()` is no word: it is asked for a name where a proof of the type reads it, and for nothing else.
        in_type: bool,
    },
    /// A `let` whose value runs no action and none of whose binders a written name referenced, standing at its pattern: one that does nothing where no proof the elaborator writes reads a binder of it either, by `binders`, and nothing after it rests on a case it holds its value to, by `cases`. `name` is what its pattern names where it is one binder with a name.
    Let {
        name: Option<String>,
        at: Option<Extent>,
        /// The whole of its pattern, from its head where it is a structure's, and where its value is placed (`Lowered::place` of `curios-surface`): where elaboration notes that the `let` settled a type written outside it. `None` for one written nowhere.
        pattern: Option<Extent>,
        value: Option<Extent>,
        binders: Vec<WrittenBinder>,
        /// Whether its pattern is its one binder, a name or a `_`, so that what the binder binds is the whole value: a pattern that takes the value apart binds parts of it, however few.
        bare: bool,
        /// Where each part of its pattern that holds the value to a case stands, a constructor or a structure that writes one within: whether what follows reads that case is elaboration's to say. One written nowhere has no place, and is taken to be read.
        cases: Vec<Option<Extent>>,
    },
}

impl Unread {
    /// Every written binder the site is about.
    pub fn binders(&self) -> &[WrittenBinder] {
        match self {
            Unread::Binder { binder, .. } | Unread::Wildcard { binder, .. } => {
                std::slice::from_ref(binder)
            }
            Unread::Let { binders, .. } => binders,
        }
    }

    /// The site with every binder of a definition `names` maps re-keyed to the name it maps it to, as witnesses are named anew by every lowering.
    pub fn renamed(&self, names: &BTreeMap<Global, Global>) -> Self {
        let mut site = self.clone();
        let binders = match &mut site {
            Unread::Binder { binder, .. } | Unread::Wildcard { binder, .. } => {
                std::slice::from_mut(binder)
            }
            Unread::Let { binders, .. } => binders.as_mut_slice(),
        };
        for binder in binders {
            *binder = binder.renamed(names);
        }
        site
    }
}

/// A written binder, by the definition it is written in and its place among that definition's written binders: what the label of the lowered scope closed over it keeps for elaboration (`curios-surface`'s `WrittenPlace`), and what a later lowering of the declaration unchanged gives it too — so one key names it to the elaborator's credits and to a recompile over a baseline. Neither half is a counter another compilation shares.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[curios_archive::archived(key)]
pub struct WrittenBinder {
    /// `None` for the term a program closes with, which declares nothing.
    pub declaration: Option<Global>,
    pub ordinal: u32,
}

/// What a written binder binds, read off the form that binds it, as written: what a question about a place answers it as, where it is bound and where it is read, and what it is painted as.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub enum Binds {
    /// A parameter, answered as a local: one a function's, a lambda's or a function type's parameters write, a destructured one's leaves among them, or a family's, a structure's or a concept's parameters and indices, or a constructor's payload.
    Parameter,
    /// A parameter whose stated type ends, past every function's telescope, in a sort ([`Term::ends_in_sort`](crate::Term::ends_in_sort)), answered as a local.
    TypeParameter,
    /// A `let`'s or a match arm's binder, answered as a local.
    Local,
    /// A structure's field, answered as the field.
    Field,
    /// A tuple type's field, answered as a field of no structure.
    TupleField,
    /// A concept's method, answered as the method's declaration.
    Method,
}

impl Binds {
    /// What a binder binding this is painted as.
    pub fn class(self) -> Class {
        match self {
            Binds::Parameter => Class::Parameter,
            Binds::TypeParameter => Class::TypeParameter,
            Binds::Local => Class::Local,
            Binds::Field | Binds::TupleField => Class::Field,
            Binds::Method => Class::Method,
        }
    }
}

impl WrittenBinder {
    /// This binder re-keyed to the name `names` maps the definition it is written in to, where it maps it: a witness's, lowered under its place in its module and then named by what its signature spells.
    pub fn renamed(&self, names: &BTreeMap<Global, Global>) -> Self {
        Self {
            declaration: self
                .declaration
                .map(|declaration| names.get(&declaration).copied().unwrap_or(declaration)),
            ..*self
        }
    }
}
