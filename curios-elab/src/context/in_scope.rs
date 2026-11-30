//! What a context reads of the units in scope, where its own stores hold nothing under a name.
//!
//! A unit is judged against the units before it: the frames and the registries ask the scope on a miss ([`Established`](crate::Established)) and are answered by reference into what it holds of the declaration, consed in the compile's table as it was first read, so nothing of a scope is defined or keyed again, and a compile pays for the declarations of its scope that it reads.
//!
//! **A scope is read and never written.** Its units are finished, so an answer holds for as long as the context does, and no cache is held against one. What a context writes — the unit's own declarations, a refused one's undoing — is its own stores', above the scope.

use {
    curios_common::Qualifier,
    curios_core::{
        Applications, FuncType, Global, ParameterField, RecGroup, Subterm, Term, Totality,
        UniverseContext, Variance,
    },
};

/// One recursive group a unit in scope declares: the group, the names its members are defined under in member order, and the universe context its declaration states.
///
/// The context is the item's and not the group's, because that is whose parameters a member's levels are ([`curios_core::RecGroup`]): a reader that opens a group at an assignment of sorts, or names its members again, asks the declaration.
#[derive(Debug, Clone)]
pub struct DefinedGroup {
    pub group: RecGroup,
    pub names: Vec<Global>,
    pub universe_context: UniverseContext,
}

/// One definition of a unit in scope, as a declaration reads it, every part a reference: its terms and its scheme into what the scope holds of it, consed in the compile's table as it was first read, and what its elaboration concluded into the unit that declares it.
#[derive(Debug, Clone, Copy)]
pub struct Defined<'a> {
    pub type_: &'a Term,
    /// What the name unfolds to: a definition's body, a group's member as the group's projection, and nothing where the definition is a proof ([`curios_core::Definition::proof`]).
    pub body: Option<&'a Term>,
    pub universe_context: &'a UniverseContext,
    /// What its unit's elaboration concluded of it as it published it ([`crate::Classified::totality`]), `Partial` where it filed nothing: elaboration's own conclusion, and the only answer this checker has. The certifier reads the certifier's record of the unit instead, which is what makes its verdict a second one ([`curios-cert`'s README](../../../curios-cert/README.md)).
    pub totality: Totality,
    /// How it applies its parameters, where its publication filed that ([`crate::Classified::applications`]).
    pub applications: Option<&'a Applications>,
    /// The vector its publication filed, empty where it filed none ([`crate::Vectors::variances`]).
    pub variances: &'a [Variance],
    /// The vector of each field of its value its publication filed, empty where it filed none ([`crate::Vectors::field_variances`]).
    pub field_variances: &'a [Vec<Variance>],
    /// The field of one of its binders its value is, where it is one ([`crate::Vectors::parameter_field`]).
    pub parameter_field: Option<ParameterField>,
    /// The sort its value inhabits, where its value is a type ([`curios_core::Definition::value_sort`]), and nothing where the definition is a proof — the mark withholds this with the body, and both are read through [`curios_core::Definition::published`].
    pub value_sort: Option<&'a Term>,
    /// The module declaring it.
    pub island: Qualifier,
}

impl<'a> Defined<'a> {
    /// Its vector, with how many arguments one spine applies it in full by, where it is irrelevant in some level: what a context files for a definition of its own unit (`Context::record_vectors`), read here off what its unit filed.
    pub fn irrelevance(&self) -> Option<(&'a [Variance], usize)> {
        self.variances
            .contains(&Variance::Irrelevant)
            .then_some((self.variances, self.arity()))
    }

    /// The vector of field `slot` of its value, with its arity, where some field is irrelevant in some level: what a context files for a definition of its own unit (`Context::record_vectors`), read here off what its unit filed.
    pub fn field_irrelevance(&self, slot: usize) -> Option<(&'a [Variance], usize)> {
        if !self
            .field_variances
            .iter()
            .flatten()
            .any(|variance| *variance == Variance::Irrelevant)
        {
            return None;
        }

        Some((self.field_variances.get(slot)?.as_slice(), self.arity()))
    }

    /// The field of one of its binders its value is, with its arity: what a context files for a definition of its own unit (`Context::record_vectors`), read here off what its unit filed.
    pub fn parameter_field(&self) -> Option<(ParameterField, usize)> {
        Some((self.parameter_field?, self.arity()))
    }

    /// How many arguments one spine applies it in full by: its type's outer telescope.
    fn arity(&self) -> usize {
        match &**self.type_ {
            Subterm::FuncType(FuncType { telescope, .. }) => telescope.len(),
            _ => 0,
        }
    }
}
