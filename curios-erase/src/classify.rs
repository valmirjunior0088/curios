//! What a declaration and a binder's type say of a value's shape, shared by every erasure walk: the view of a nominal declaration's payload that says which of its fields are stored ([`constructor_entries`]), with the carrier shape of each ([`field_shape`]), and what a binder's type says of every value it holds ([`binder_shape`]): erasure is the last walk that still holds the Core types, so a shape is recorded here, a field's read by explication (`curios-explicate`) when it decides a family's encoding and a binder's by `curios-cps`'s storage analysis when it decides what a reference may feed, and by `curios-anf`'s monoid rebase when it asks what a recursion answers.
//!
//! **Only a declaration drops a type.** A structure's fields and a constructor's payload are classified once, against the declaration's own signature, and every construction and elimination reads that one row. A function type and an anonymous tuple type have no declaration: the type a value of one stands at differs from site to site by a substitution or a refinement, and a domain one site reads as a universe another reads as a variable, where a proof is one at every site. So a tuple has a field for each member that is no proof ([`Eraser::tuple_mask`]), a function has a parameter for each binder, and what [`Eraser::is_erasable`] decides of a slot that is there is only what fills it.

use {
    crate::{
        AtSorts, Eraser, Error, Sorts, advance_assumed, erased, reduced, registered_family,
        registered_record,
    },
    curios_analysis::Erased,
    curios_cert::Reader,
    curios_common::recurse,
    curios_core::Bound,
    std::collections::BTreeSet,
};

/// The payload view of a nominal declaration's telescope: one entry per binder — its label, whether it is erased, and the recorded carrier shape of a kept one — classifying each domain with the *preceding* binders assumed as fresh opaque variables at their declared types, in the frame the caller opened ([`Eraser::is_erasable`]). That opaque-open discipline is what makes a row a fact of its declaration at its sorts, the same at every instantiation of its levels and parameters, so this is the only walk that computes one; the terminal body is ignored. It pairs with a concrete walk over the actual values: the row decides which to drop, the concrete walk erases the kept ones against their (dependent, instantiated) types. An erased entry's shape is `Opaque`; nothing reads it.
pub fn constructor_entries<B: Bound>(
    lowering: &mut Eraser<'_>,
    context: &mut Reader,
    telescope: curios_core::Telescope<B>,
) -> Result<Vec<(Option<String>, bool, curios_anf::FieldShape)>, Error> {
    let mut entries = Vec::new();
    let mut cursor = telescope.cursor();
    while let Some(curios_core::Entry {
        hint,
        domain: type_,
        ..
    }) = cursor.entry()
    {
        let label = hint.map(str::to_string);
        let erasable = lowering.is_erasable(context, &type_)?;
        let shape = match erasable {
            true => curios_anf::FieldShape::Opaque,
            false => field_shape(lowering, context, &mut BTreeSet::new(), &type_)?,
        };
        advance_assumed(context, &mut cursor, &type_);
        entries.push((label, erasable, shape));
    }
    Ok(entries)
}

/// The erased carrier shape of a kept field's declared type — the full recorder behind [`curios_anf::FieldShape`]. `Immediate` iff every runtime value of the type lives in the uniform carrier's immediate population — an intrinsic head riding the i31 carrier, or a chain of single-field collapses (a structure with one relevant field, a tuple left with one member) landing on one. `Number` is a `Nat` or `Int`, an i31 while small and a boxed magnitude past it. The other shaped answers name the erased carrier the type always takes: the boxed `Flt` struct, a packed `Bytes`, a list rope, a closure at its telescope's arity, a boxed product row at its relevant width, or a multi-constructor family. Everything unstated answers `Opaque`, a `Handle` among it, which is an i31 or a reference its host made and so of no one shape, and the asymmetry is the point: a conservative answer only misses an encoding or a census entry, an aggressive one would corrupt what is spent on it.
///
/// `visited` makes the chain-chasing terminate: a self-referential struct elaborates (it is merely uninhabited), so the recursion through nominal declarations can cycle, and a cycle classifies `Opaque`. The chain recurses into at most one field per level, so the set is the ancestor chain and never needs unwinding.
fn field_shape(
    lowering: &mut Eraser<'_>,
    context: &mut Reader,
    visited: &mut BTreeSet<AtSorts>,
    type_: &curios_core::Term,
) -> Result<curios_anf::FieldShape, Error> {
    shape_walk(lowering, Rows::Named, context, visited, type_)
}

/// Whether a value of `type_` is a proof, read off the sort of the type. One answer at every reading of the type: no proposition stands where a type is wanted, so no substitution turns one into data, or data into one, and no equation does of an arm a run takes. Where no run comes a type may read as the other, and what is read of a member that has no field there ends its block (`Outcome::read_of_a_proof`), or have no sort ([`erased`](erased())), and a value of it is no proof, as it is kept there.
pub fn is_proof(context: &mut Reader, type_: &curios_core::Term) -> Result<bool, Error> {
    Ok(matches!(erased(context, type_)?, Some(Some(Erased::Proof))))
}

/// What `type_` says of every value of it a binder holds ([`curios_anf::BinderShape`]): read by the walk a field's shape is read by, so a value and a field of one type agree, with a type whose values are rows answering nothing rather than naming the row — a value is held as a reference whatever row it holds.
///
/// A proof states nothing. It is held as what stands in for it, the unit constant or a function, and a proposition that is a variable here may be either at a caller, so no one shape is true of every value held. Its type is not read any further: a bound decided by a computation is left unrun.
///
/// Nor does a function, or a value at a type a computation decides ([`decided`]), whichever half it is in: neither's type is asked for its sort.
pub fn binder_shape(
    lowering: &mut Eraser<'_>,
    context: &mut Reader,
    type_: &curios_core::Term,
) -> Result<Option<curios_anf::BinderShape>, Error> {
    if matches!(&**type_, curios_core::Subterm::FuncType(_)) || decided(context, type_) {
        return Ok(None);
    }
    // Nor does a type where no run comes: no binder there holds a value.
    let Some(None | Some(Erased::Type)) = erased(context, type_)? else {
        return Ok(None);
    };

    Ok(
        match shape_walk(
            lowering,
            Rows::Unnamed,
            context,
            &mut BTreeSet::new(),
            type_,
        )? {
            curios_anf::FieldShape::Immediate => Some(curios_anf::BinderShape::Immediate),
            curios_anf::FieldShape::Number => Some(curios_anf::BinderShape::Number),
            curios_anf::FieldShape::Flt => Some(curios_anf::BinderShape::Flt),
            curios_anf::FieldShape::Bytes => Some(curios_anf::BinderShape::Bytes),
            curios_anf::FieldShape::List => Some(curios_anf::BinderShape::List),
            curios_anf::FieldShape::Closure(_)
            | curios_anf::FieldShape::Product(_)
            | curios_anf::FieldShape::Family(_)
            | curios_anf::FieldShape::Opaque => None,
        },
    )
}

/// Whether which of several formers `type_` is follows what it is computed from, told by its arms ([`Reader::arm_heads`]). It states no shape, in a field or at a binder, and is left unrun.
///
/// **Told by the text, and never by whether running it ends.** What a shape decides is emitted, so a type run as far as a budget goes would have the module follow the budget, and what was remembered when it ran.
fn decided(context: &Reader, type_: &curios_core::Term) -> bool {
    context.arm_heads(type_).is_some_and(|heads| heads.several)
}

/// Whether a walk names a product's or a family's row, which registers it in the fragment, or answers `Opaque` for one: what a value needs, and what keeps reading a value's type from registering a row the program never builds.
#[derive(Clone, Copy)]
enum Rows {
    Named,
    Unnamed,
}

/// What a mask says a value is, a nominal declaration's row's or a tuple type's: no relevant field, exactly one, at its place in the telescope, which the value is, or a row of two or more.
///
/// A declaration's mask is its own, so the answer holds at every instantiation: one reading that erases a field the declaration keeps, a parameter instantiated at a universe, holds the value as the declaration lays it out all the same.
#[derive(Clone, Copy)]
pub enum Relevance {
    None,
    One(usize),
    Many,
}

impl Relevance {
    pub fn of(mask: &[bool]) -> Self {
        let mut relevant = mask
            .iter()
            .enumerate()
            .filter(|&(_, &erased)| !erased)
            .map(|(place, _)| place);
        match (relevant.next(), relevant.next()) {
            (None, _) => Self::None,
            (Some(place), None) => Self::One(place),
            (Some(_), Some(_)) => Self::Many,
        }
    }
}

/// The shape of the entry at `place` of `telescope`, the one its mask keeps, which the value is. Each entry before it is a fresh variable assumed at its type: the entry may be a tuple type that names one, and which of its members are proofs is read off the sorts of their types.
fn entry_shape<B: Bound>(
    lowering: &mut Eraser<'_>,
    rows: Rows,
    context: &mut Reader,
    visited: &mut BTreeSet<AtSorts>,
    telescope: curios_core::Telescope<B>,
    place: usize,
) -> Result<curios_anf::FieldShape, Error> {
    const SHORT: &str = "a cursor stands at an entry short of its telescope's length";

    assert!(
        place < telescope.len(),
        "erase: the entry a mask keeps is one of its telescope's"
    );

    context.scoped(|context| {
        let mut cursor = telescope.cursor();
        for _ in 0..place {
            let curios_core::Entry { domain, .. } = cursor.entry().expect(SHORT);
            advance_assumed(context, &mut cursor, &domain);
        }
        let curios_core::Entry { domain, .. } = cursor.entry().expect(SHORT);

        shape_walk(lowering, rows, context, visited, &domain)
    })
}

/// The walk behind [`field_shape`] and [`binder_shape`]. A nominal type is what its declaration's row says ([`Relevance`]), read where the row is registered, and `rows` says whether a product or a family names its row.
///
/// It is bracketed here and not where it calls itself, since it is reached by a row as well: reading a structure registers its row, which reads the shape of each field, and the structures of one group may hold one another as deep as the group is long.
fn shape_walk(
    lowering: &mut Eraser<'_>,
    rows: Rows,
    context: &mut Reader,
    visited: &mut BTreeSet<AtSorts>,
    type_: &curios_core::Term,
) -> Result<curios_anf::FieldShape, Error> {
    recurse(|| shape_within(lowering, rows, context, visited, type_))
}

/// [`shape_walk`], one level of it.
fn shape_within(
    lowering: &mut Eraser<'_>,
    rows: Rows,
    context: &mut Reader,
    visited: &mut BTreeSet<AtSorts>,
    type_: &curios_core::Term,
) -> Result<curios_anf::FieldShape, Error> {
    if decided(context, type_) {
        return Ok(curios_anf::FieldShape::Opaque);
    }
    let reduced = reduced(context, type_)?;
    match &*reduced {
        curios_core::Subterm::Intrinsic(
            curios_core::Intrinsic::BoolType | curios_core::Intrinsic::ByteType,
        ) => Ok(curios_anf::FieldShape::Immediate),
        // A `Nat` or `Int` rides the i31 only while it is small and is a boxed magnitude past it, so it is sometimes an immediate: not `Immediate`, but a shape of its own the family encoding can still discriminate.
        curios_core::Subterm::Intrinsic(
            curios_core::Intrinsic::NatType | curios_core::Intrinsic::IntType,
        ) => Ok(curios_anf::FieldShape::Number),
        curios_core::Subterm::Intrinsic(curios_core::Intrinsic::FltType) => {
            Ok(curios_anf::FieldShape::Flt)
        }
        curios_core::Subterm::Intrinsic(curios_core::Intrinsic::BytesType) => {
            Ok(curios_anf::FieldShape::Bytes)
        }
        curios_core::Subterm::Intrinsic(curios_core::Intrinsic::ListType(_)) => {
            Ok(curios_anf::FieldShape::List)
        }
        // The field is kept, so the codomain does not erase; the value is a closure over every binder of the outermost telescope, which is the arity the lowering gives it.
        curios_core::Subterm::FuncType(curios_core::FuncType { telescope, .. }) => {
            Ok(curios_anf::FieldShape::Closure(telescope.len()))
        }
        curios_core::Subterm::StructType(struct_type) => {
            let name = lowering.named(
                struct_type.name,
                Sorts::of(&struct_type.universes.qualities),
            );
            // A struct that reaches itself is uninhabited but elaborates, so its own registration is still in flight here and there is no row to read yet. Answering `Opaque` costs a shape no value will ever occupy.
            let Some(relevance) = lowering.struct_relevance(context, name)? else {
                return Ok(curios_anf::FieldShape::Opaque);
            };
            match relevance {
                Relevance::None => Ok(curios_anf::FieldShape::Opaque),
                // The cycle the family arm below cuts, cut here too: a struct naming itself elaborates, so chasing its one relevant field returns to this declaration and the chain never lands. Guarding only where the chain continues keeps `visited` the ancestor chain rather than a seen-set.
                Relevance::One(place) => {
                    if !visited.insert(name) {
                        return Ok(curios_anf::FieldShape::Opaque);
                    }
                    let fields = registered_record(context, &struct_type.name)
                        .at(&struct_type.universes)
                        .fields_at(&struct_type.params)?;

                    entry_shape(lowering, rows, context, visited, fields, place)
                }
                Relevance::Many => match rows {
                    Rows::Named => Ok(lowering
                        .struct_row(context, name)?
                        .schema
                        .map_or(curios_anf::FieldShape::Opaque, |schema| {
                            curios_anf::FieldShape::Product(schema)
                        })),
                    Rows::Unnamed => Ok(curios_anf::FieldShape::Opaque),
                },
            }
        }
        // An anonymous tuple's row is shared by every tuple of its width and records no shape, so there is no type to declare a slot at — the chain still runs through a tuple its mask leaves one member, which is that member.
        curios_core::Subterm::TupleType(curios_core::TupleType { telescope }) => {
            match Relevance::of(&lowering.tuple_mask(context, &reduced)?) {
                Relevance::One(place) => {
                    entry_shape(lowering, rows, context, visited, telescope.clone(), place)
                }
                Relevance::None | Relevance::Many => Ok(curios_anf::FieldShape::Opaque),
            }
        }
        // A family whose constructors all carry nothing is its constructor's number, the `Nat` zero where there is one. Any other multi-constructor family is its own shape, and its *identity* is what a typed slot needs — never chased, whatever its encoding. A single-constructor family is always its payload row under the collapsed encoding, so the chain continues through it exactly as through a newtype struct; the `visited` guard cuts the cycle a legitimately recursive one would otherwise spin in.
        curios_core::Subterm::InductType(induct_type) => {
            let name = lowering.named(
                induct_type.name,
                Sorts::of(&induct_type.universes.qualities),
            );
            let family = |lowering: &mut Eraser<'_>, context: &mut Reader| match rows {
                Rows::Named => Ok(curios_anf::FieldShape::Family(
                    lowering.family_identity(context, name)?,
                )),
                Rows::Unnamed => Ok(curios_anf::FieldShape::Opaque),
            };
            let Some(relevances) = lowering.constructor_relevances(context, name)? else {
                // Its row is being registered right now: a field of it is the one reaching it, so a family of one constructor is a cycle, and one of several is named by the identity it has already.
                return match registered_family(context, &induct_type.name)
                    .constructors()
                    .len()
                {
                    1 => Ok(curios_anf::FieldShape::Opaque),
                    _ => family(lowering, context),
                };
            };
            match relevances.as_slice() {
                [_, ..]
                    if relevances
                        .iter()
                        .all(|relevance| matches!(relevance, Relevance::None)) =>
                {
                    Ok(curios_anf::FieldShape::Immediate)
                }
                // One payload is the value itself.
                [Relevance::One(place)] => {
                    if !visited.insert(name) {
                        return Ok(curios_anf::FieldShape::Opaque);
                    }
                    let induct_decl = registered_family(context, &induct_type.name);
                    let (tag, _) = induct_decl
                        .constructors()
                        .first()
                        .expect("a family of one constructor");
                    let payload = induct_decl
                        .at(&induct_type.universes)
                        .payload(tag, &induct_type.params)
                        .expect("erase: constructor instantiates at its inductive's parameters")?;

                    entry_shape(lowering, rows, context, visited, payload, *place)
                }
                // Two payloads or more of one constructor are the family's own row, which the collapsed encoding lays out exactly as the equivalent struct.
                _ => family(lowering, context),
            }
        }
        _ => Ok(curios_anf::FieldShape::Opaque),
    }
}
