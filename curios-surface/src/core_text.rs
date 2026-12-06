//! Curios/Core: Core written in the surface grammar with nothing left to an elaborator, and one decorator.
//!
//! **A form builds a node, its template, and a decorator sets what differs.** Each surface form a node is written in builds one node with every field it does not spell at a default stated once, for that kind of node, in its module here; `#{field = value, …}` before the form sets each field the node holds otherwise. A label is the field's Core name, a struct-valued field is written nested as a struct literal whose omitted fields keep the template's, and an enum-valued field takes its variant's Core name. One label is no field: `node` names the node a form fills where it is other than the one the form builds, as a constructor's value is written as the call of the constructor's definition under `#{node = Variant}`. So the shortest text is the canonical one, and a node prints with a decorator exactly where it is not what its form builds.
//!
//! **A decorator attaches to the next whole operand.** A primary — a name, a literal, a call — takes it as it stands; a larger form is parenthesized under it, and so is a decorated call's head, so `(#{universes = {levels = [0]}} /f)(@Nat, 2)` sets the instance of the name and not of the call.
//!
//! **A node met again may be named.** Under [`Spelling::with_sharing`](crate::Spelling::with_sharing) a whole write writes a node with children that it meets more than once in full where it first meets it, under `#{share = k}`, and as `#{shared = k} _` everywhere after, so a term whose tree outgrows its graph is written in its graph's size. A reader hands back that one node for each, and refuses a key it has not read or reads twice. Nothing else writes the form, so every other print is what it was.
//!
//! **Every name is written as the spelling handed in spells it.** Curios/Core proper — a dump, a certifier's refusal, the round-trip — is written under a spelling that says so ([`Spelling::core_text`](crate::Spelling::core_text)), every global by its absolute path or by the shortening that spelling sets.
//!
//! **A reader's spelling writes the same forms as a reader writes them.** Under any other spelling — a diagnostic's, and every term a reader is shown — no decorator is written, an intrinsic is its surface name or operator (`Nat`, `2 + 3`), a sort's level and a name's instance follow the name as `.{…}`, a level metavariable is `?u1`, a type former's η-form is the former, a constructor's value and a record literal leave their family's parameters out, and a metavariable is `?7`. That spelling is for a reader, who cannot write most of what a decorator states, and reads back as no term.
//!
//! **A binder is written by its hint, renamed where it would capture or has none, and a whole write states the rest of its label before the word.** The decorator before a binder's word states the label Core keeps for it field by field, as one before a node states the node's, `#{written = 1, proof = true} h`: where the binder sits among its declaration's written binders, and that it binds a proof. The reader opens the binder's local at that place and states the mark on the node it builds; a binder that states something and is otherwise written as its type alone is written `_`, which reads back as no hint. A term's position, which Core's equality does not read, is left out: two terms printed alike are one term to every judgment.
//!
//! **Each node kind's form and template live in a module of their own, its reader beside its writer.** A sort and the levels it is at, an intrinsic, a function, a tuple, a nominal family or record, a match, a binding, a name, a nominal declaration's form, and the forms only lowering writes, which a shown tree alone holds, in a program's spelling. A reader builds what its form builds and sets what the decorator states, refusing a field its node does not hold; [`to_core`] reads a file's items, making the items a form implies where a reader puts them. A writer builds the tree its form is, Curios/Core's own or a shown one ([`Rendered`]), which the program's printer lays out as it lays out a program.

#[cfg(test)]
mod tests;

mod frame;
pub use frame::*;

mod read;
pub use read::*;

mod item;
pub use item::*;

mod binding;
use binding::*;

mod declaration;
pub use declaration::*;

mod family;
use family::*;

mod function;
use function::*;

mod intrinsic;
use intrinsic::*;

mod matching;
use matching::*;

mod name;
use name::*;

mod sort;
use sort::*;
pub use sort::{
    level_parts_text, level_spelled, parameter_index, reader_level, universe_context_written,
};

mod transient;
use transient::*;

mod tuple;
use tuple::*;

use {
    crate::{IntrinsicOperand, Lowered, Node, Rendered, Transient, embed},
    curios_core::{Build, Free, Sharing, Subterm, Term},
};

/// A term a print writes: Core's, or the lowered one. One writer writes both, each node by the form of its shape, so a Core term is written as the term it is, no copy made of it, and a lowered term beside it, a form only lowering writes where the tree written is a shown one.
pub trait Printable: Build + IntrinsicOperand {
    /// The node taken out of its handle where no other occurrence holds it, and copied otherwise: one of Core's shapes over the term, or, of a lowered term alone, the form only lowering writes that it is.
    fn into_shape(self) -> Result<Subterm<Self>, Transient>;

    /// The node's identity: one for every occurrence of one node, and for no other node while this term lives.
    fn identity(&self) -> usize;

    /// How many distinct nodes the term's graph holds.
    fn distinct_nodes(&self) -> usize;

    /// Whether the node holds a child term.
    fn has_children(&self) -> bool;

    /// Whether `name` occurs free in the term.
    fn mentions_free(&self, name: &Free) -> bool;

    /// The identity of the node `sharing` holds equal to this one, this one where it held none: how a whole write knows a node it met before, a child a binder's opening copied being the node it copies. A lowered term is written whole nowhere, and is known by its own node.
    fn canonical(&self, sharing: &Sharing) -> usize;

    /// Whether the term is a hole lowering wrote, which a lowered term alone is: a place left to elaboration, as an unsolved metavariable is one in either term.
    fn is_lowered_hole(&self) -> bool;

    /// This term as a lowered one: what the translation to a program's tree reads.
    fn lowered(&self) -> Lowered;

    /// The Core term `term` as this term.
    fn of_core(term: &Term) -> Self;
}

impl Printable for Term {
    fn into_shape(self) -> Result<Subterm<Term>, Transient> {
        Ok(Term::unwrap_or_clone(self))
    }

    fn identity(&self) -> usize {
        Term::identity(self)
    }

    fn distinct_nodes(&self) -> usize {
        Term::distinct_nodes(self)
    }

    fn has_children(&self) -> bool {
        self.as_ref().any_child_term(&mut |_| true)
    }

    fn mentions_free(&self, name: &Free) -> bool {
        Term::mentions_free(self, name)
    }

    fn canonical(&self, sharing: &Sharing) -> usize {
        sharing.share(self).identity()
    }

    fn is_lowered_hole(&self) -> bool {
        false
    }

    fn lowered(&self) -> Lowered {
        embed(self)
    }

    fn of_core(term: &Term) -> Self {
        term.clone()
    }
}

impl Printable for Lowered {
    fn into_shape(self) -> Result<Subterm<Lowered>, Transient> {
        match self.into_node() {
            Node::Core(subterm) => Ok(subterm),
            Node::Transient(transient) => Err(transient),
        }
    }

    fn identity(&self) -> usize {
        Lowered::identity(self)
    }

    fn distinct_nodes(&self) -> usize {
        Lowered::distinct_nodes(self)
    }

    fn has_children(&self) -> bool {
        self.any_child_term(&mut |_| true)
    }

    fn mentions_free(&self, name: &Free) -> bool {
        Lowered::mentions_free(self, name)
    }

    fn canonical(&self, _: &Sharing) -> usize {
        Lowered::identity(self)
    }

    fn is_lowered_hole(&self) -> bool {
        matches!(&**self, Node::Transient(Transient::Hole(_)))
    }

    fn lowered(&self) -> Lowered {
        self.clone()
    }

    fn of_core(term: &Term) -> Self {
        embed(term)
    }
}

/// `term` as the tree a print lays out under `frame`, with no bound on its descent: [`sub`] is the guarded door every child goes through.
pub fn core_written<T: Printable, D: Rendered>(term: T, frame: Frame<'_, D>) -> crate::Term<D> {
    match term.into_shape() {
        Ok(subterm) => shape_written(subterm, frame),
        Err(transient) => transient_written(transient, frame),
    }
}

/// One of Core's shapes, over the term a print writes, as the tree its form is.
pub fn shape_written<T: Printable, D: Rendered>(
    subterm: Subterm<T>,
    frame: Frame<'_, D>,
) -> crate::Term<D> {
    match subterm {
        Subterm::Sort(sort) => sort_written(sort, frame),
        Subterm::Intrinsic(intrinsic) => intrinsic_written(intrinsic, frame),
        Subterm::Foreign(foreign) => foreign_written(foreign, frame),
        Subterm::FuncType(function) => function_type_written(function, frame),
        Subterm::Func(function) => function_written(function, frame),
        Subterm::Apply(apply) => apply_written(apply, frame),
        Subterm::TupleType(tuple) => tuple_type_written(tuple, frame),
        Subterm::Tuple(tuple) => tuple_written(tuple, frame),
        Subterm::Proj(projection) => projection_written(projection, frame),
        Subterm::InductType(family) => family_written(family, frame),
        Subterm::Variant(variant) => variant_written(variant, frame),
        Subterm::StructType(record) => record_written(record, frame),
        Subterm::Struct(literal) => literal_written(literal, frame),
        Subterm::Match(elimination) => match_written(elimination, frame),
        Subterm::Let(binding) => let_written(binding, frame),
        Subterm::Rec(group) => rec_written(group, frame),
        Subterm::Instance(instance) => instance_written(instance, frame),
        Subterm::Var(var) => var_written(var, frame),
        Subterm::Metavar(metavar) => metavar_written(metavar, frame),
    }
}
