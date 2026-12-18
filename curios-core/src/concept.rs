//! The registry entry for a concept — a record-shaped interface — carried beside its record's in the concept's item ([`Nominal::Concept`](super::Nominal::Concept)).
//!
//! A concept lowers to a nominal structure, its representation public where the concept is unsealed, whose [`StructDecl`] entry drives literals and projections; this entry adds what resolution needs on top: what each superclass edge reaches. Its scheme, its parameters and its fields' labels are its record's, stated once there, a superclass field's label empty. Resolution itself — witness keys, head keys, and the instance search — is elaboration machinery and lives in `curios-elab`.

use {
    super::{
        Build, Entry, Field, Free, Global, Proj, Shaped, StructDecl, Subterm, Telescope, Term,
    },
    curios_common::Plicity,
};

/// One concept declaration's registry entry, beside its record ([`Nominal::Concept`](super::Nominal::Concept)): what its record states, it reads there.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct ConceptDecl {
    /// What each superclass edge reaches: the super concept's qualified name, one per `use` field of the concept's field telescope ([`StructDecl::fields`](super::StructDecl::fields)), in field order. Where an edge stands is its field's mark, which the telescope states; what it reaches is read off the field's elaborated type where the concept's fields are elaborated — so an alias of a concept application is an edge — and is empty until then. The graph over all concepts is acyclic, checked as each concept's edges are recorded.
    pub supers: Vec<Global>,
}

impl ConceptDecl {
    /// Each superclass edge as its position among `fields` — the concept's own field telescope — beside the concept it reaches. A concept whose edges are not recorded yet answers with none.
    pub fn edges(&self, fields: &Telescope<()>) -> Vec<(usize, Global)> {
        fields
            .marks()
            .into_iter()
            .enumerate()
            .filter(|(_, mark)| *mark == Plicity::Witness)
            .map(|(position, _)| position)
            .zip(self.supers.iter().copied())
            .collect()
    }
}

/// The label each field of a concept's record `record` names its method by, in field order: a superclass edge's empty, whatever word its binder is written by, since no method is named by one.
pub fn method_labels<T: Shaped>(record: &StructDecl<T>) -> Vec<&str> {
    let fields = record.fields();

    fields
        .marks()
        .into_iter()
        .zip(fields.labels())
        .map(|(mark, label)| match mark {
            Plicity::Witness => "",
            _ => label,
        })
        .collect()
}

/// The method at field `field` of the concept `name`, whose record is `record`, as a call of it fills it, at the concept's own levels: its type, the one group a call fills — the concept's parameters, each hidden and a dictionary it takes a witness the call is to find, the witness of the concept itself, found after them, then where the field's type is a function its parameters, under their marks — ending in the field's type or its function's result; and its η-form, the field projected off the witness, applied to those parameters where it has them. `None` where the concept declares no such field, and for a superclass edge, which has no label.
///
/// **The one statement of a method's call.** A method named by its path is its concept's field, so no definition states this: elaboration writes a method as its η-form at an instance of the concept's levels, and a call of it opened at its arguments is the projection off the witness the call fills.
pub fn method_spelling(name: Global, record: &StructDecl, field: &str) -> Option<(Term, Term)> {
    let index = method_labels(record)
        .iter()
        .position(|label| !label.is_empty() && *label == field)?;

    // The record's telescopes are closed, so any binders open them: counted from zero, under the hints the entry keeps.
    let mut hidden = Vec::new();
    let mut parameters = Vec::new();
    let mut cursor = record.arity.cursor();
    while let Some(Entry {
        mark, hint, domain, ..
    }) = cursor.entry()
    {
        let binder = Free::local(hidden.len() as u64, hint);
        cursor.advance(Term::free_var(&binder));
        parameters.push(Term::free_var(&binder));
        // A dictionary the concept takes is found as its witness is, ahead of it; every other parameter is inferred.
        let mark = match mark {
            Plicity::Witness => Plicity::Witness,
            Plicity::Explicit | Plicity::Implicit => Plicity::Implicit,
        };
        hidden.push((mark, binder, domain));
    }
    let witness = Free::local(hidden.len() as u64, None);
    let value = Term::free_var(&witness);
    hidden.push((
        Plicity::Witness,
        witness,
        Term::struct_type_at(
            name,
            record.universe_context.identity_instance(),
            parameters.clone(),
        ),
    ));
    let projected = Field::Struct(name, index);
    let field_type = record
        .fields()
        .field_type_beneath(&parameters, &value, &projected)?;
    let method = Term::from(Subterm::Proj(Proj {
        head: value,
        field: projected,
    }));

    Some(match &*field_type {
        Subterm::FuncType(function) => {
            let mut cursor = function.telescope.cursor();
            let mut own = Vec::with_capacity(function.telescope.len());
            while let Some(Entry {
                mark, hint, domain, ..
            }) = cursor.entry()
            {
                let binder = Free::local((hidden.len() + own.len()) as u64, hint);
                cursor.advance(Term::free_var(&binder));
                own.push((mark, binder, domain));
            }
            let output = cursor.body().expect("a cursor past every entry");
            let arguments = own
                .iter()
                .map(|(mark, binder, _)| (*mark, Term::free_var(binder)))
                .collect::<Vec<_>>();
            let group = hidden.into_iter().chain(own).collect::<Vec<_>>();
            (
                Term::func_type_marked(group.clone(), output),
                Term::func_marked(group, Term::apply_marked(method, arguments)),
            )
        }
        _ => (
            Term::func_type_marked(hidden.clone(), field_type),
            Term::func_marked(hidden, method),
        ),
    })
}
