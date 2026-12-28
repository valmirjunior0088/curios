//! Erasure's readings through the certifier's door ([`curios_cert::Reader`]): each a judgment the certifier makes, its refusal turned into erasure's ([`Error::reading`]), and the walk erasure makes over what the door answers, a telescope opened a binder at a time.

use {
    crate::Error,
    curios_analysis::Erased,
    curios_cert::Reader,
    curios_core::{Advance, Bound, Exhaustion},
};

/// `term` reduced to its head, by the reduction that accepted it.
pub fn reduced(reader: &mut Reader, term: &curios_core::Term) -> Result<curios_core::Term, Error> {
    reader
        .head(term)
        .map_err(|refusal| Error::reducing(term, refusal))
}

/// The type of `term` — a name's, a neutral's, a type former's sort — as the certifier infers it.
pub fn inferred(reader: &mut Reader, term: &curios_core::Term) -> Result<curios_core::Term, Error> {
    reader
        .infer(term)
        .map_err(|refusal| Error::reading(term, refusal))
}

/// Which half a value of `type_` is in, as the certifier reads it off the type's sort (`Reader::erased`), and `None` where no run comes, the facts of the arms around it contradicting (`Reader::contradicts`).
///
/// **The one thing erasure asks of a term that its check did not ask where the term stands.** A variable is typed at what its binder states, wherever the binder stands, so under facts that contradict, `D: Sorted(b)` may be a type where it is bound and none where it is read. Whether they contradict is asked only of a refusal, and one met where they do not is a disagreement of the certifier with itself, a fault as any other is ([`Error::reading`]).
pub fn erased(
    reader: &mut Reader,
    type_: &curios_core::Term,
) -> Result<Option<Option<Erased>>, Error> {
    let refusal = match reader.erased(type_) {
        Ok(half) => return Ok(Some(half)),
        Err(refusal) => refusal,
    };
    match refusal.refusal().is_none() && unreached(reader, type_)? {
        true => Ok(None),
        false => Err(Error::reading(type_, refusal)),
    }
}

/// Whether no run comes where `reader` stands, the facts of the arms around it contradicting (`Reader::contradicts`), asked for `term`, which is read there.
pub fn unreached(reader: &mut Reader, term: &curios_core::Term) -> Result<bool, Error> {
    reader
        .contradicts()
        .map_err(|refusal| Error::reading(term, refusal))
}

/// Open the next entry of `walk` with a fresh binder assumed at `domain`, and hand the binder back.
pub fn advance_assumed(
    reader: &mut Reader,
    walk: &mut impl Advance,
    domain: &curios_core::Term,
) -> curios_core::Free {
    let binder = walk.advance_fresh(|hint| reader.fresh(hint));
    reader.assume(&binder, domain);

    binder
}

/// The binders `telescope` opens at, each a fresh variable assumed at its declared type: the abstract parameters a declaration's fields are read at.
pub fn open_opaque<B: Bound>(
    reader: &mut Reader,
    telescope: curios_core::Telescope<B>,
) -> Vec<curios_core::Term> {
    let mut cursor = telescope.cursor();
    while let Some(curios_core::Entry { domain: type_, .. }) = cursor.entry() {
        advance_assumed(reader, &mut cursor, &type_);
    }
    cursor.into_args()
}

/// What a miss of a declaration is: erasure reads the term the certifier accepted through the certifier that accepted it, and a term it accepted names no family and no record but a registered one.
const REGISTERED: &str = "erase: a certified term names registered declarations alone";

/// The family registered under `name`, which a certified term names.
pub fn registered_family<'c>(
    reader: &'c Reader,
    name: &curios_core::Global,
) -> &'c curios_core::InductDecl {
    reader.induct_decl(name).expect(REGISTERED)
}

/// The record registered under `name`, which a certified term names.
pub fn registered_record<'c>(
    reader: &'c Reader,
    name: &curios_core::Global,
) -> &'c curios_core::StructDecl {
    reader.struct_decl(name).expect(REGISTERED)
}
