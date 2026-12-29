//! What a judgment reads of the declarations that stand before it, lent by whoever runs it.
//!
//! **Two questions, each by name.** A judgment asks a declaration's signature, or what it unfolds to, and nothing else of any declaration but its own item's. A third is the order's ([`Standing`](crate::Standing)) and no judgment's: whether a name is one of a unit accepted before this module. Where a declaration is stored, which build judged it and what it was made from are the lender's to know, and no judgment can ask: the trait has no question for them.
//!
//! **What a name opens is the lender's to say, and the certifier's to hold a judgment to.** Whoever lends says what a judgment may come to through a name it is answered of ([`Environment::reached`]), by the item that declares it, and a judgment is answered of nothing it has not come to so ([`TopLevel`](super::TopLevel)).
//!
//! **Lent, for as long as the judgment lasts.** An answer borrows from the environment, so a judgment reads the one node a declaration holds however often it asks, and whoever lends writes nothing while a judgment reads.

use curios_core::{
    Applications, Global, InductDecl, Polarity, Recursion, Sort, StructDecl, Term, Totality,
    UniverseContext, Variance,
};

/// The declarations a judgment may read, each as the walk that judged it stated it.
///
/// It answers for what it holds. Whether a name stands where a judgment asks it is not its to say: the judgment is answered nothing of one that does not ([`Standing`](crate::Standing)), and a name answered nothing for is undeclared to it, whichever question asked.
pub trait Environment {
    fn signature(&self, name: &Global) -> Option<Signature<'_>>;

    fn body(&self, name: &Global) -> Option<Body<'_>>;

    /// Whether a unit an earlier walk accepted whole declares `name`, so that it stands on that walk's word.
    fn believed(&self, name: &Global) -> bool;

    /// The names a judgment may come to through `name`, whichever part of it is asked: what its type reaches, where a signature is all that is answered of it ([`signature_alone`]), and otherwise all that the item declaring it reaches, with the names the item declares. A name nothing is answered for opens nothing.
    fn reached(&self, name: &Global) -> Vec<Global>;
}

/// The signature of `name`, where that is all `lent` answers of it: it is the former of nothing, and what it unfolds to is handed to nobody, being a proof's, a recursion's not shown to end or a `foreign`'s. Its type is then all a judgment can come to through it, and nothing else of the item that declares it can reach one.
pub fn signature_alone<'l>(lent: &'l dyn Environment, name: &Global) -> Option<Signature<'l>> {
    let (signature, body) = (lent.signature(name)?, lent.body(name)?);
    let of_no_former = signature.family.is_none()
        && signature.record.is_none()
        && signature.polarities.is_none()
        && signature.variances.is_none();
    let unfolds_to_nothing =
        body.value.is_none() && body.value_sort.is_none() && body.recursion.is_none();

    (of_no_former && unfolds_to_nothing).then_some(signature)
}

/// What a declaration is to a judgment that does not unfold it: its type and scheme, the registry entry it is the former of, and what the certifier concluded of it.
#[derive(Debug, Clone, Copy)]
pub struct Signature<'a> {
    pub type_: &'a Term,
    pub universes: &'a UniverseContext,
    /// The sort its value inhabits, where it is a definition whose value is a type and states it ([`curios_core::Definition::value_sort`]): checked where the definition was checked.
    pub value_sort: Option<&'a Sort>,
    /// The family it is the former of.
    pub family: Option<&'a InductDecl>,
    /// The record it is the former of, a structure's or the one a concept's witnesses are values of.
    pub record: Option<&'a StructDecl>,
    pub totality: Totality,
    /// How the family or record it is the former of uses each parameter: `None` of one whose strict positivity was refused, and of what is no former.
    pub polarities: Option<&'a [Polarity]>,
    /// How two instances of the family or record it is the former of compare in each universe parameter: `None` of one no walk computed, and of what is no former.
    pub variances: Option<&'a [Variance]>,
    /// How it applies its parameters, where it applies one every use of which is seen.
    pub applications: Option<&'a Applications>,
}

impl<'a> Signature<'a> {
    /// Whether it is a former whose strict positivity was refused, which files no vector.
    pub fn positivity_refused(&self) -> bool {
        (self.family.is_some() || self.record.is_some()) && self.polarities.is_none()
    }
}

/// What a declaration unfolds to.
#[derive(Debug, Clone, Copy)]
pub struct Body<'a> {
    /// `None` for something with a type and no body: a definition marked a proof ([`curios_core::Definition::proof`]), whose body its own check read and no judgment after it does, a definition whose item's recursion does not descend, a `foreign`, and a fixture's opaque head.
    pub value: Option<&'a Term>,
    /// The sort that value inhabits, as [`Signature::value_sort`] states it.
    pub value_sort: Option<&'a Sort>,
    /// The recursion it is a member of and its position there, where it is one whose value it has: a call of it stands under its name, and unfolds only on demand ([`curios_core::Member`]).
    pub recursion: Option<(&'a Recursion, usize)>,
    /// The scheme it is generalized under: it unfolds only at an instance that states the scheme whole ([`UniverseContext::stated_by`]).
    pub universes: &'a UniverseContext,
}
