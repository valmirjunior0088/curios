//! The eraser: a certified Core unit erased into the erased representation through the checked builder. Its entry points are `unit`'s and the expression walk is `walk`'s; every other child is an `impl Eraser` block erasing one family of forms. The `Eraser` itself is declared here, where every child reads its private state.

use {
    crate::{AtSorts, Environment, Sorts},
    curios_common::Keyed,
    curios_surface::SyntaxRegistry,
    std::{
        collections::{BTreeMap, BTreeSet, HashMap},
        rc::Rc,
    },
};

mod walk;
use walk::*;
pub use walk::{ErasedNames, Outcome};

mod unit;
pub use unit::{ERASE_ITEM, ERASE_UNIT, ErasedProgram, erase_program, erase_unit};

mod binding;

mod function;
pub use function::function_type;

mod aggregate;

mod eliminate;

mod recursion;

mod intrinsic;
use intrinsic::*;

mod suspension;

mod crossing;

mod typed;

#[cfg(test)]
pub mod test_support;

/// What one item's walk read of the types it met, each answer filed by the term as it stands: the type each term was read at ([`Eraser::type_of`]), whether a value of a type carries nothing at run time ([`Eraser::is_erasable`]) and which members of a tuple type are proofs ([`Eraser::tuple_mask`]). Dropped at every top-level item and before the entry, which is what bounds it, and set aside for each arm, where a case in force reads every type by value ([`Eraser::in_arm`]).
#[derive(Default)]
struct Readings {
    types: HashMap<curios_core::Term, curios_core::Term>,
    erasable: HashMap<curios_core::Term, bool>,
    masks: HashMap<curios_core::Term, Rc<[bool]>>,
}

/// The operands bound inside hidden arguments, which the elaborator fills with values it shares, and inside an index that states a payload, which it found as well ([`Eraser::in_hidden`]): each is bound once and named again wherever one of them holds its term at its type, for as long as the block it was bound in is open ([`Eraser::in_block`]) and within the body it was bound in ([`Eraser::in_body`]).
#[derive(Default)]
struct Hidden {
    /// Whether the walk stands inside one of them, where alone an operand is filed or asked for.
    entered: bool,
    /// Each operand in scope, by its term and the type it was walked at.
    operands: HashMap<Keyed<(curios_core::Term, curios_core::Term)>, curios_anf::Atom>,
    /// What the block being filled has filed, taken out as it closes.
    filed: Vec<Keyed<(curios_core::Term, curios_core::Term)>>,
}

/// One item's erasure state: the checked builder constructing its fragment and the environment mapping Core names to their operands there.
pub struct Eraser<'s> {
    builder: curios_anf::Builder,
    environment: Environment,
    /// The erased forms of the items this one may name.
    externals: Externals<'s>,
    /// The library's declarations erasure builds a value of or reads one by: an option, which a host's row takes and answers, and the equality a transport is over.
    syntax: SyntaxRegistry,
    /// The names the item declares, and the sorts this form of it is read at: an occurrence of one at those sorts is the item's own, bound in this fragment at none.
    own: (Vec<curios_core::Global>, Sorts),
    /// Whether judging the item withdrew a refused arm ([`CertifiedUnit::withdrew`](crate::CertifiedUnit::withdrew)): each arm is then asked, before it is read, whether it is one.
    withdrew: bool,
    /// The name and sorts each value the fragment imports stands for, in the order the builder minted them.
    values: Vec<AtSorts>,
    /// The name and sorts each function the fragment imports stands for, in the order the builder minted them.
    functions: Vec<AtSorts>,
    /// The definition each emitted function descends from, innermost last, paired with how many anonymous ones have been minted under it. See [`Eraser::derived_hint`].
    owners: Vec<(String, usize)>,
    /// The family identity of each inductive whose row is being registered right now. An inductive is legitimately recursive, so classifying its fields reaches itself; the identity is minted before that walk begins, so the recursive lookup answers from here rather than re-entering the registration.
    pending_families: BTreeMap<AtSorts, curios_anf::FamilyId>,
    /// The structures whose row is being registered right now. A self-referential structure is uninhabited but elaborates, and unlike an inductive its schema is only decided *after* its fields are classified — so the cycle is cut by declining to name a schema rather than by naming one early.
    in_flight: BTreeSet<AtSorts>,
    /// What the walk read of the types it met, for the item being erased and the arm being walked ([`Readings`]).
    readings: Readings,
    /// The operands bound inside the hidden arguments of the body being walked ([`Hidden`]).
    hidden: Hidden,
    /// The extent of each computed recursive member's initializer, by the identity it was minted as. The erased verifier refuses a member by that identity after the module holding it is gone, so the frame for the refusal is kept here rather than in the representation, whose nodes are the stored-unit format and carry no extents.
    extents: BTreeMap<curios_anf::ValueId, curios_core::Extent>,
    /// The name each member of a group and each import was minted for, for the same refusal: it knows identities alone.
    names: ErasedNames,
}
