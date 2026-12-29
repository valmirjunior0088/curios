//! A unit as its walk filed it, and the digest erasure records of a part it read of one.

use {
    super::{Certification, Held, held},
    curios_cert::{Body, Environment, Signature, signature_alone},
    curios_common::digest,
    curios_core::{
        Applications, Declarations, Global, InductDecl, InductParts, Item, ItemRun, Items, Places,
        Polarity, Sharing, StructDecl, Totality, UniverseContext, Variance,
    },
};

/// A unit as its walk filed it: the module the walk accepted, where that module holds each name, and the record the walk filed of it. How a walk reads a unit it does not judge again: a unit in scope (`Globals::mount`), a baseline a walk over another text of the unit adopts verdicts from, and a unit a stage outside the certifier digests a part of ([`part_digest`]).
///
/// **The record answers for every name the module holds**: a totality for each definition and both vectors for each family and record, as every walk's record does, and a unit is made of its walk's accepted answer whole ([`Unit`](crate::Unit)). So each is read here per name, and a miss is a construction bug of the compiler's own, read as one; bytes no walk wrote, a cabinet's damaged or a forger's, are outside the claim ([the soundness board](../../../documentation/design/soundness/the-soundness-board.md)).
#[derive(Clone, Copy)]
pub struct Filed<'a> {
    pub declarations: &'a Declarations,
    pub places: &'a Places,
    pub certification: &'a Certification,
}

/// What a read of a filed record that misses a name the unit holds is.
const ANSWERS: &str = "a filed record answers for every name its unit holds";

impl<'a> Filed<'a> {
    /// The certifier's verdict on the definition `name`, which this unit holds.
    pub fn totality(&self, name: &Global) -> Totality {
        self.certification.totality(name).expect(ANSWERS)
    }

    /// What this unit holds `name` at, read by its record's verdict: with nothing to unfold to where that is `Unfounded`.
    fn held(&self, name: &Global) -> Option<Held<'a>> {
        held(self.declarations, self.places, name).map(|held| held.by(self.totality(name)))
    }

    /// The signature of `name`, as this unit holds it and its record concludes of it.
    pub(crate) fn signature(&self, name: &Global) -> Option<Signature<'a>> {
        let Held {
            type_,
            value_sort,
            universes,
            ..
        } = self.held(name)?;

        Some(Signature {
            type_,
            universes,
            value_sort,
            family: self.declarations.induct_decl(self.places, name),
            record: self.declarations.struct_decl(self.places, name),
            totality: self.totality(name),
            polarities: self.polarities(name),
            variances: self.variances(name),
            applications: self.applications(name),
        })
    }

    /// What `name` unfolds to, as this unit holds it.
    pub(crate) fn body(&self, name: &Global) -> Option<Body<'a>> {
        self.held(name).map(Held::unfolds)
    }

    /// What a judgment may come to through `name`, by what `lent`, which answers of it by this unit, says of it: nothing where the unit does not hold it.
    pub(crate) fn reached(&self, name: &Global, lent: &dyn Environment) -> Vec<Global> {
        match self.places.place(name) {
            Some(place) => reached_through(&self.declarations.items, place.item(), name, lent),
            None => Vec::new(),
        }
    }

    /// The polarity vector of the family or record this unit holds under `name`: `None` where it holds none there.
    pub fn polarities(&self, name: &Global) -> Option<&'a [Polarity]> {
        self.vectored(name)
            .then(|| self.certification.polarities(name).expect(ANSWERS))
    }

    /// The variance vector of the family or record this unit holds under `name`: `None` where it holds none there.
    pub fn variances(&self, name: &Global) -> Option<&'a [Variance]> {
        self.vectored(name)
            .then(|| self.certification.variances(name).expect(ANSWERS))
    }

    /// How the definition `name`, which this unit holds, applies its parameters, where it applies one every use of which is seen.
    pub fn applications(&self, name: &Global) -> Option<&'a Applications> {
        self.certification.applications(name)
    }

    /// Whether this unit holds a family or a record under `name`, whose vectors its record files.
    fn vectored(&self, name: &Global) -> bool {
        self.declarations
            .nominal(self.places, name)
            .is_some_and(|nominal| nominal.inductive().is_some() || nominal.record().is_some())
    }
}

/// What a judgment may come to through `name`, which the item of `items` at `place` declares, by what `lent` answers of it ([`Environment::reached`]).
pub fn reached_through(
    items: &Items,
    place: usize,
    name: &Global,
    lent: &dyn Environment,
) -> Vec<Global> {
    match signature_alone(lent, name) {
        Some(signature) => signature.type_.reaches().into_iter().collect(),
        None => {
            let mut reached = items.reached(place).into_owned();
            reached.extend(items.names(place));

            reached
        }
    }
}

/// The digest of what a read reads of `name`, a declaration `unit` holds, as its record concludes of it: of its body where `body`, and otherwise of its signature, as a walk digests a part it read of a unit in scope (`read_digest`). It is what erasure, which reads declarations through the certifier, records of a read and asks the read again by, so both compare one digest. `Ok(None)` where the unit holds no such name.
pub fn part_digest(unit: Filed<'_>, name: &Global, body: bool) -> Result<Option<String>, String> {
    if unit.places.place(name).is_none() {
        return Ok(None);
    }

    answer_digest(unit.signature(name), unit.body(name), body)
}

/// The digest of what a judgment over `environment` is answered of `name`, its body where `body` and its signature otherwise: of what a walk settled or stands on, asked of its lender. `Ok(None)` where it lends nothing of the name.
pub fn lent_digest(
    environment: &dyn Environment,
    name: &Global,
    body: bool,
) -> Result<Option<String>, String> {
    answer_digest(environment.signature(name), environment.body(name), body)
}

fn answer_digest(
    signature: Option<Signature<'_>>,
    unfolds: Option<Body<'_>>,
    body: bool,
) -> Result<Option<String>, String> {
    match body {
        true => unfolds.map(body_digest).transpose(),
        false => signature.map(signature_digest).transpose(),
    }
}

/// The digest of what a read of a declaration's body is answered with: what it unfolds to and the recursion it is a member of, whole.
///
/// **A member's body is its whole recursion.** Whoever is handed a member is handed the recursion it is one of ([`curios_core::Member::recursion`]) under the one name it asked by: two recursions are compared member for member, and a climb of one reads every body. So a read of any member digests the names of them all, which decide the call a stuck form is kept as, and every part each one holds.
///
/// **Every field is decided on here**: the answer is taken apart whole, so one it gains is no part of a digest unread. Of the scheme it is the two counts an instance states it by ([`UniverseContext::stated_by`]), which say whether a body is handed over at an instance at all; its constraints are the signature's, read by whoever instantiates it.
///
/// Each term is consed alone (`Sharing`), so it is digested under no position and under its binders' names: two parts that digest alike are one to every judgment, and two that differ in a name alone are judged again, which costs a judgment and admits nothing.
fn body_digest(body: Body<'_>) -> Result<String, String> {
    let Body {
        value,
        value_sort,
        recursion,
        universes:
            UniverseContext {
                parameter_count,
                quality_count,
                constraints: _,
            },
    } = body;
    let sharing = Sharing::new();
    let recursion = recursion.map(|(recursion, index)| {
        let members = recursion
            .members()
            .map(|(name, member)| {
                let scopes = member
                    .scopes()
                    .map(|scope| (scope.arity() as u64, sharing.share(scope.body())))
                    .collect::<Vec<_>>();

                (*name, scopes)
            })
            .collect::<Vec<_>>();

        (index as u64, members)
    });
    // The sort a definition states for its value goes with what it unfolds to, since a read of it is noted as one of the body.
    let unfolds = (
        value.map(|value| sharing.share(value)),
        value_sort.cloned(),
        recursion,
        (*parameter_count as u64, *quality_count as u64),
    );

    curios_archive::to_bytes(&unfolds).map(|bytes| digest(&bytes))
}

/// The digest of what a read of a declaration's signature is answered with: its type, its universe context, the registry entry it carries but for what elaboration alone states of one, the variance vector it carries aside, which no judgment reads, and the certifier's verdict on it, its totality and its entry's vectors. Its terms are digested as [`body_digest`]'s are.
///
/// Every field is decided on here, as [`body_digest`] decides on a body's.
fn signature_digest(signature: Signature<'_>) -> Result<String, String> {
    let Signature {
        type_,
        universes,
        value_sort,
        family,
        record,
        totality,
        polarities,
        variances,
        applications,
    } = signature;
    let sharing = Sharing::new();
    // An entry as the certifier reads one: what elaboration alone records is left out.
    let family = family.map(|declaration| {
        let shared = declaration.shared(&sharing);
        let InductParts {
            universe_context,
            arity,
            constructors,
            result_sort,
            rep_public: _,
            polarities: _,
            variances: _,
        } = shared.parts();
        InductDecl::new(
            universe_context.clone(),
            arity.clone(),
            constructors.clone(),
            result_sort.clone(),
            false,
        )
    });
    let record = record.map(|declaration| StructDecl {
        rep_public: false,
        polarities: Vec::new(),
        variances: Vec::new(),
        ..declaration.shared(&sharing)
    });
    let part = (
        sharing.share(type_),
        // Held by both parts: the publication is read by `sort_of` with nothing run, and a reader's own value sort is stated through it, so a verdict may rest on it whichever read the asking walk recorded, and covering it twice refuses an adoption that would have stood rather than standing on one that would not.
        value_sort.cloned(),
        universes.clone(),
        family,
        record,
        totality,
        polarities.map(<[Polarity]>::to_vec),
        variances.map(<[Variance]>::to_vec),
        applications.cloned(),
    );

    curios_archive::to_bytes(&part).map(|bytes| digest(&bytes))
}

impl Filed<'_> {
    /// Whether `item` is this unit's own: stored byte for byte as the unit stores its ([`ItemRun::identity`]). What erasure, walking a module over a baseline, asks of an item the module holds where the baseline held another or none.
    pub fn owns(&self, item: &Item) -> bool {
        let items = &self.declarations.items;

        item.declared_names()
            .first()
            .and_then(|name| self.places.place(name))
            .and_then(|place| match items.part(place.item()) {
                Some(stored) => Some(stored.digest),
                None => ItemRun::identity(&items[place.item()]).ok(),
            })
            .is_some_and(|held| ItemRun::identity(item) == Ok(held))
    }
}
