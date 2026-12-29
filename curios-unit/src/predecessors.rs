//! What earlier units established, as the thing a later one is compiled against.

use {
    crate::{Filed, Unit},
    curios_core::{Declarations, Global, Lexicon},
    curios_elab::Preceding,
    curios_erase::ErasedUnit,
    curios_lower::PreparedText,
    curios_surface::Anchors,
};

/// The units already compiled, in dependency order.
///
/// Borrowed rather than merged, and re-derived per fold step rather than held across one: a slice borrow is free to rebuild, and the driver needs its vector back to push the unit it just produced.
// Not `Scope`, though resolving names against them is most of what they are for: that is `curios-core`'s binder scope, and two public types spelled alike one crate apart is a collision a reader has to resolve every time.
#[derive(Clone, Copy)]
pub struct Predecessors<'a> {
    units: &'a [&'a Unit],
}

impl<'a> Predecessors<'a> {
    /// Everything `units` established, in dependency order. With no predecessors nothing is in scope, so the unit compiled against them defines every name it mentions.
    pub fn over(units: &'a [&'a Unit]) -> Self {
        Self { units }
    }

    /// The units themselves, in dependency order.
    ///
    /// For a consumer that needs more than one projection at a time — the certifier's environment is built from each unit's module *and* its certification together, which the driver assembles beside the walk that reads it.
    pub fn units(&self) -> &'a [&'a Unit] {
        self.units
    }

    /// The resolution state of each predecessor written as a program, for `curios-lower`: a unit read from Curios/Core holds no lowering, so a later lowering resolves nothing it declares ([`Unit::text`]).
    ///
    /// A slice of that crate's own opaque type, not of anything unpacked here — which is what lets its tables stay private while still being layered rather than copied.
    pub fn text(&self) -> Vec<&'a PreparedText> {
        self.units.iter().filter_map(|unit| unit.text()).collect()
    }

    /// The elaborated module of each predecessor, for the certifier's environment and for a report that spells a predecessor's name.
    pub fn cores(&self) -> Vec<&'a Declarations> {
        self.units.iter().map(|unit| unit.core()).collect()
    }

    /// Each predecessor as a scope reads one ([`Unit::preceding`]), for `curios-elab`'s `Established`: a scope read by name, with nothing keyed for the compile.
    pub fn placed(&self) -> Vec<Preceding<'a>> {
        self.units.iter().map(|unit| unit.preceding()).collect()
    }

    /// What a report spells each predecessor's names by, beside [`Predecessors::cores`]: the lexicon each keeps, made the first time a report is made over it.
    pub fn lexicons(&self) -> Vec<&'a Lexicon> {
        self.units.iter().map(|unit| unit.lexicon()).collect()
    }

    /// Each predecessor as its walk filed it ([`Unit::filed`]): what `curios-erase`'s `Erasures` asks what a part read of a unit digests to.
    pub fn filed(&self) -> Vec<Filed<'a>> {
        self.units.iter().map(|unit| unit.filed()).collect()
    }

    /// Where the declarations of each predecessor lie in its text, in dependency order: what a report placed in one of them is resolved against, after the anchors of the unit it is about.
    pub fn anchors(&self) -> Vec<&'a Anchors> {
        self.units.iter().map(|unit| unit.anchors()).collect()
    }

    /// Whether each predecessor is the compiler's own ([`Unit::fixed`]), in dependency order: what each stage is told beside its view of them, so that nothing records a read of one.
    pub fn fixed(&self) -> Vec<bool> {
        self.units.iter().map(|unit| unit.fixed()).collect()
    }

    /// How many laws the units file of what a call of `name` calls, which a search for a proof applies by itself ([`curios_elab::Classifications::laws_of`]): none of a name no unit here declares.
    pub fn laws_of(&self, name: &Global) -> usize {
        self.units
            .iter()
            .find(|unit| unit.places().place(name).is_some())
            .map_or(0, |declaring| {
                let called = declaring.called(name);

                self.units
                    .iter()
                    .map(|unit| unit.classifications().laws_of(called).count())
                    .sum()
            })
    }

    /// The erased forms of each predecessor's items, for `curios-erase`'s `Erasures`: one per unit, beside [`Predecessors::filed`], which they were erased from.
    pub fn erased(&self) -> Vec<&'a ErasedUnit> {
        self.units.iter().map(|unit| unit.erased()).collect()
    }
}
