//! The universe a type inhabits, as conversion classifies it: its quality, `Prop` for a strict proposition, and its level.

#[cfg(test)]
mod tests;

use {
    crate::{
        Binders, Context, Opened, SortReader, reduce_forced, synth_neutral, zonk_solved_term_metas,
    },
    curios_common::recurse,
    curios_core::{
        Bound, Build, FuncType, InductType, Instance, Intrinsic, Level, Mention, Produced, Quality,
        ReduceError, Sort, StructType, Subterm, Term, TupleType, instantiate_universes,
    },
};

/// [`Sort::is_prop`] as `reader` asks it, counted while a recorder listens where the answer is taken for a sort the declaration leaves to a caller ([`SortReader::answering`]).
pub fn is_prop_to(sort: &Sort, context: &Context, reader: SortReader) -> bool {
    reader.answering(context, sort.quality);
    sort.is_prop()
}

/// Whether `type_` is known to be a strict proposition, as `reader` asks it under the binders a problem is posed under and those a walk has opened: its sort is read ([`sort_of_under`]) and is `Prop`. A type no sort is read of is not known to be one, and its asker goes on as for a type: it compares, keeps or computes what a proposition would have spared it.
pub fn is_prop_under(
    context: &mut Context,
    binders: &Binders,
    opened: &mut Opened,
    type_: &Term,
    reader: SortReader,
) -> Result<bool, ReduceError> {
    let sort = sort_of_under(context, binders, opened, type_)?;

    Ok(sort.is_some_and(|sort| is_prop_to(&sort, context, reader)))
}

/// The sort of `type_`, `None` where none is read: a type headed by a local whose type is not in hand, a binder a walk or a comparison opened that this reading was not handed, or by a declaration not found, a type only an arm's equation makes one, read where that equation is not in force, and any type built over one. Any two inhabitants of a `Prop` are definitionally equal (proof irrelevance), so a conversion problem at a prop type is discharged without comparing the sides. No sort is made up where none is read: each asker says what a miss is where it asks, and one that takes it for no proposition under-approximates prop-ness, which is sound; the reverse (a non-prop reported as a prop) is the unsound direction and never happens. An unsolved metavariable is classified by its own type rather than defaulted, at the quality and the level that type states, so one whose type is `Prop` is a proposition before it is solved — which is what makes `p` in `@P: Prop, @p: P` a bound at its insertion, parked and filled once `P` is known, where defaulting would read it as an ordinary implicit nothing retries. A quality still open is handed back as it stands, a metavariable or a declaration's parameter, and is no proposition's to [`Sort::is_prop`].
pub fn sort_of(context: &mut Context, type_: &Term) -> Result<Option<Sort>, ReduceError> {
    sort_of_in(context, &mut Opened::default(), type_)
}

/// [`sort_of`] under the binders a surrounding telescope walk has opened. The `opened` scope is threaded rather than installed on the [`Context`], because assuming a binder bumps the mutation stamp that validates the memoization caches, and a walk that assumed at every binder would invalidate them.
pub fn sort_of_in(
    context: &mut Context,
    opened: &mut Opened,
    type_: &Term,
) -> Result<Option<Sort>, ReduceError> {
    sort_of_under(context, &Binders::default(), opened, type_)
}

/// [`sort_of_in`] for a type a conversion problem holds, under the binders the problem is posed under ([`Binders`]) as well.
pub fn sort_of_under(
    context: &mut Context,
    binders: &Binders,
    opened: &mut Opened,
    type_: &Term,
) -> Result<Option<Sort>, ReduceError> {
    known(read_under(
        context,
        binders,
        opened,
        type_,
        Reading::Reduced,
    ))
}

/// The sort `type_` lands in as it is written ([`Reading::Written`]), `None` where none is read, as [`sort_of`] answers: what the certifier types it at, which the reduct's may sit below. Read with its solutions in it: a solved metavariable would answer the level it was born at, and the certifier meets its solution alone.
pub fn written_sort_of(context: &mut Context, type_: &Term) -> Result<Option<Sort>, ReduceError> {
    let type_ = zonk_solved_term_metas(context, type_);

    known(read_under(
        context,
        &Binders::default(),
        &mut Opened::default(),
        &type_,
        Reading::Written,
    ))
}

/// Which spelling of a type its sort is read off.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Reading {
    /// Its reduct's, each part's among them: the least sort it is known to land in.
    Reduced,
    /// The type's as it is written, each part's among them but the element of a list, a box or an `Io`, which the certifier reads by its reduct: a call lands where its declaration answers, whatever type it comes to, which is the sort typing gives it.
    Written,
}

/// What was read, a type no sort is read of as `None`.
fn known(read: Result<Sort, NoSort>) -> Result<Option<Sort>, ReduceError> {
    match read {
        Ok(sort) => Ok(Some(sort)),
        Err(NoSort::Untyped) => Ok(None),
        Err(NoSort::Refused(refusal)) => Err(refusal),
    }
}

/// Why [`read_under`] reads no sort.
enum NoSort {
    /// Reduction refused: the budget ran out, or a universe instance did not fit its scheme.
    Refused(ReduceError),
    /// The type is headed by a local or a declaration whose type is not in hand, or is no sort where the reading stands, or is built over a type that is.
    Untyped,
}

impl From<ReduceError> for NoSort {
    fn from(refusal: ReduceError) -> Self {
        Self::Refused(refusal)
    }
}

/// [`sort_of_under`], a type no sort is read of a failure of its own, so each former hands it up from the part it was met in.
///
/// Remembered per type while the context stands as it did (`Caches::sorts`), for a type with no loose index that names none of `opened` and none of `binders`: such a type's sort is a function of the context alone, and probing here, at every field and domain the rules below ask about, is what makes a record of two fields at one type cost one classification. One that names a binder of `opened` and none of `binders` is remembered by `opened`, for as long as the binders it names stand. A type that names a problem's binder is classified each time, and a miss is never remembered: read where the binders are not in hand no sort is read of it, and that answer remembered would be served to a reading that has them, a verdict following the order of questions.
fn read_under(
    context: &mut Context,
    binders: &Binders,
    opened: &mut Opened,
    type_: &Term,
    reading: Reading,
) -> Result<Sort, NoSort> {
    let unbound = type_.reach() == 0 && (!type_.has_local_free() || !binders.names_one_in(type_));
    // The tables hold the reduct's sort alone.
    let kept = unbound && reading == Reading::Reduced;
    let under_opened = kept && opened.names_one_in(type_);
    let remembered = kept && !under_opened;
    if remembered && let Some(sort) = context.cached_sort(type_) {
        return Ok(sort);
    }
    if under_opened && let Some(sort) = context.opened_sort(opened, type_) {
        return Ok(sort);
    }

    // With room to recurse, and each level paid for from the budget as the certifier's reading pays for its own: a former's rule reads each of its parts here again, as deep as the type nests.
    context.enter_level()?;
    let sort = recurse(|| classify_under(context, binders, opened, type_, reading));
    context.leave_level();
    let sort = sort?;
    // A sort read while its quality is unsolved is the answer of this reading alone: the next one may meet it solved.
    if remembered && !matches!(sort.quality, Quality::Meta(_)) {
        context.record_sort(type_.clone(), sort.clone());
    }
    if under_opened && !matches!(sort.quality, Quality::Meta(_)) {
        context.record_opened_sort(opened, type_.clone(), sort.clone());
    }

    Ok(sort)
}

/// [`read_under`]'s rules, one per type former.
fn classify_under(
    context: &mut Context,
    binders: &Binders,
    opened: &mut Opened,
    type_: &Term,
    reading: Reading,
) -> Result<Sort, NoSort> {
    if reading == Reading::Written
        && let Some(universe) = synth_neutral(context, binders, opened, type_)?
    {
        return sort_from_universe(context, &universe);
    }

    // Asked of the type as written, before anything is run to classify it.
    if let Some(level) = declared_into_prop(context, binders, opened, type_)? {
        return Ok(Sort::prop_at(level));
    }
    if let Some(sort) = published_sort(context, type_)? {
        return Ok(sort);
    }

    let reduced = reduce_forced(context, type_.clone())?;

    Ok(match &*reduced {
        Subterm::InductType(InductType {
            name, universes, ..
        }) => match context.induct_facet(name, universes, |at| at.result_sort()) {
            Some(result_sort) => {
                let result_sort = result_sort.map_err(ReduceError::Universe)?;
                sort_from_universe(context, &result_sort)?
            }
            None => return Err(NoSort::Untyped),
        },
        Subterm::StructType(StructType {
            name, universes, ..
        }) => match context.struct_facet(name, universes, |at| at.result_sort()) {
            Some(result_sort) => {
                let result_sort = result_sort.map_err(ReduceError::Universe)?;
                sort_from_universe(context, &result_sort)?
            }
            None => return Err(NoSort::Untyped),
        },
        // A *non-empty* record of propositions is a proposition. The empty tuple `{}` is unit rather than a proposition, so it stays `Type` (the `_` arm): a computation answering it is data, kept and run, where one at a proposition is a proof, erased unevaluated and owing proof totality; and it fits a `Type` parameter, the `A` of the `bind` every `!` calls among them, which no proposition does.
        Subterm::TupleType(TupleType { telescope, .. }) if !telescope.is_empty() => {
            // A later field may mention an earlier one, so each opened binder joins `opened` before the walk descends. See the `FuncType` arm below for what leaving it out costs. Each field is opened once, at every binder before it: opening binder by binder would rewrite every later field, whose metavariable spines name every earlier one.
            let mut levels = Vec::new();
            let mut quality = Quality::Prop;
            let mark = opened.len();
            telescope.walk_producing(|_, hint, ty| {
                let field = read_under(context, binders, opened, &ty, reading)?;
                quality = Sort::join(quality, field.quality);
                levels.push(field.level);
                let binder = context.fresh(hint);
                let variable = Term::free_var(&binder);
                opened.push(binder, ty);
                Ok::<_, NoSort>(variable)
            })?;
            opened.truncate(mark);

            Sort {
                quality,
                level: Level::max(levels),
            }
        }
        // The empty tuple `{}` is unit — it quantifies over nothing, so level 0 is the answer rather than a default, and like `Prop` below it is not worth reporting as a fallback.
        Subterm::TupleType(_) => Sort::type_at(Level::zero()),
        // An intrinsic type former states its own level.
        //
        // A closed intrinsic is small: it quantifies over nothing, so it sits at level 0. A parameterized one carries its parameter's level — `List : Type u -> Type u` — and pinning those at 0 would claim the type is smaller than it is, which is the unsound direction: it is what would let a large type be stored in a small universe.
        Subterm::Intrinsic(intrinsic) => match intrinsic {
            Intrinsic::BoolType
            | Intrinsic::NatType
            | Intrinsic::ByteType
            | Intrinsic::IntType
            | Intrinsic::FltType
            | Intrinsic::BytesType
            | Intrinsic::HandleType
            | Intrinsic::LatchType => Sort::type_at(Level::zero()),
            Intrinsic::ListType(element)
            | Intrinsic::BoxType(element)
            | Intrinsic::IoType(element) => {
                let element = element.clone();
                // A list, box, or description of proofs is not itself a proposition — it has length, identity, or an effect, so its inhabitants are distinguishable and proof irrelevance does not apply. It lands at `Type` whatever its element's quality, at the element's level. For `Io` that is what keeps sort-driven erasure from dropping a description of a proof and its host effect with it.
                Sort::type_at(
                    read_under(context, binders, opened, &element, Reading::Reduced)?.level,
                )
            }
            // An intrinsic *value* in type position is not a shape this can classify, and unlike the formers above it is not expected.
            //
            // Listed exhaustively rather than caught by a wildcard, because the wildcard's answer is *wrong* for any former added after it: it pins the level at 0 while `curios-cert`'s `sort_of_intrinsic` reads the parameter's, and nothing catches the disagreement until the fixed prelude's certifier recheck reports a ground `Type` against a `Type.{u}`, naming no item. Every other intrinsic match in the workspace is exhaustive; this one has to be too, so a new former forces a level decision at compile time instead of inheriting a default.
            Intrinsic::Bytes(..)
            | Intrinsic::BytesAppend { .. }
            | Intrinsic::BytesConcat { .. }
            | Intrinsic::BytesEql(..)
            | Intrinsic::BytesGet { .. }
            | Intrinsic::BytesLen(..)
            | Intrinsic::BytesReplicate { .. }
            | Intrinsic::BytesSlice { .. }
            | Intrinsic::Bool(..)
            | Intrinsic::BoolAnd(..)
            | Intrinsic::BoolEql(..)
            | Intrinsic::BoolOr(..)
            | Intrinsic::BoolXor(..)
            | Intrinsic::Byte(..)
            | Intrinsic::ByteToNat(..)
            | Intrinsic::ByteBelow(..)
            | Intrinsic::Latch
            | Intrinsic::LatchTripped { .. }
            | Intrinsic::LatchTrip { .. }
            | Intrinsic::Box { .. }
            | Intrinsic::BoxGet { .. }
            | Intrinsic::BoxSet { .. }
            | Intrinsic::Flt(..)
            | Intrinsic::FltAbs(..)
            | Intrinsic::FltAdd(..)
            | Intrinsic::FltCopysign(..)
            | Intrinsic::FltDiv(..)
            | Intrinsic::FltEql(..)
            | Intrinsic::FltFma(..)
            | Intrinsic::FltLt(..)
            | Intrinsic::FltLe(..)
            | Intrinsic::FltMax(..)
            | Intrinsic::FltMin(..)
            | Intrinsic::FltMul(..)
            | Intrinsic::FltNeg(..)
            | Intrinsic::FltOfLeBytes { .. }
            | Intrinsic::FltRem(..)
            | Intrinsic::FltRoundIntegral(..)
            | Intrinsic::FltSqrt(..)
            | Intrinsic::FltSub(..)
            | Intrinsic::FltToInt { .. }
            | Intrinsic::FltToLeBytes(..)
            | Intrinsic::FltToNat { .. }
            | Intrinsic::FltMantissa { .. }
            | Intrinsic::FltExponent { .. }
            | Intrinsic::Handle(..)
            | Intrinsic::Int(..)
            | Intrinsic::IntAdd(..)
            | Intrinsic::IntAnd(..)
            | Intrinsic::IntDiv { .. }
            | Intrinsic::IntEql(..)
            | Intrinsic::IntLe(..)
            | Intrinsic::IntMul(..)
            | Intrinsic::IntOr(..)
            | Intrinsic::IntRem { .. }
            | Intrinsic::IntShl(..)
            | Intrinsic::IntShr(..)
            | Intrinsic::IntSub(..)
            | Intrinsic::IntToFlt(..)
            | Intrinsic::IntToNat { .. }
            | Intrinsic::IntXor(..)
            | Intrinsic::IntAbs(..)
            | Intrinsic::IoBind { .. }
            | Intrinsic::IoPure { .. }
            | Intrinsic::IoSuspend { .. }
            | Intrinsic::IoAdvance { .. }
            | Intrinsic::List { .. }
            | Intrinsic::ListAppend { .. }
            | Intrinsic::ListConcat { .. }
            | Intrinsic::ListGet { .. }
            | Intrinsic::ListLen { .. }
            | Intrinsic::ListMap { .. }
            | Intrinsic::ListFold { .. }
            | Intrinsic::ListSlice { .. }
            | Intrinsic::ListSet { .. }
            | Intrinsic::Nat(..)
            | Intrinsic::NatAdd(..)
            | Intrinsic::NatAnd(..)
            | Intrinsic::NatDiv { .. }
            | Intrinsic::NatEql(..)
            | Intrinsic::NatLe(..)
            | Intrinsic::NatMul(..)
            | Intrinsic::NatOr(..)
            | Intrinsic::NatPow(..)
            | Intrinsic::NatRem { .. }
            | Intrinsic::NatShl(..)
            | Intrinsic::NatShr(..)
            | Intrinsic::NatSub(..)
            | Intrinsic::NatToByte { .. }
            | Intrinsic::NatToFlt(..)
            | Intrinsic::NatToInt(..)
            | Intrinsic::NatXor(..) => {
                // An operation stuck on its operands is a neutral of the type its signature produces, so one producing a sort — a read of a list of types, a fold whose result is a type — is a type at that sort, as the certifier's lookup reads it. One producing anything else is no type, and takes the fallback.
                let produced = match intrinsic.signature(&context.syntax()).produced {
                    Produced::Fixed(produced) => Some(reduce_forced(context, produced)?),
                    Produced::Sort => None,
                };
                match produced.as_deref() {
                    Some(Subterm::Sort(Sort { quality, level })) => Sort {
                        quality: context.universes().quality(*quality),
                        level: level.clone(),
                    },
                    _ => return Err(NoSort::Untyped),
                }
            }
        },
        Subterm::Foreign(_) => unreachable!("a type is asked its sort, and a host call is a value"),
        // Π into a proposition is a proposition.
        Subterm::FuncType(FuncType { telescope, .. }) => {
            // Each opened binder must carry its domain type, not merely be substituted in. Opening with a free variable nothing can type leaves `synth_neutral` returning `None` for every occurrence of it in the codomain, and no sort is read of a type headed by one — so no sort would be read of exactly the declarations whose codomain mentions a binder: every concept wrapper, and every higher-order polymorphic function.
            let mut domains = Vec::new();
            let mark = opened.len();
            let (_, output) = telescope.walk_producing(|_, hint, domain| {
                domains.push(read_under(context, binders, opened, &domain, reading)?.level);
                let binder = context.fresh(hint);
                let variable = Term::free_var(&binder);
                opened.push(binder, domain);
                Ok::<_, NoSort>(variable)
            })?;
            // A function type takes its codomain's quality, a proposition where it answers one, at the join of its domains' levels and the codomain's.
            let output = read_under(context, binders, opened, &output, reading)?;
            domains.push(output.level);
            opened.truncate(mark);
            Sort {
                quality: output.quality,
                level: Level::max(domains),
            }
        }
        // A type-valued match (`Lt = match _ | ..` at `Prop`): its sort is its goal — `Prop` when the arms are propositions.
        Subterm::Match(m) => sort_from_universe(context, &m.goal)?,
        // A neutral type (a `Prop` hypothesis, a stuck family application, or a group forcing kept whole, its own tail the stuck form): its synthesized type is its sort, and one whose head has no type in hand is read none.
        Subterm::Var(_)
        | Subterm::Instance(_)
        | Subterm::Apply(_)
        | Subterm::Proj(_)
        | Subterm::Rec(_) => match synth_neutral(context, binders, opened, &reduced)? {
            Some(sort) => sort_from_universe(context, &sort)?,
            None => return Err(NoSort::Untyped),
        },
        Subterm::Sort(Sort { level, .. }) => {
            Sort::type_at(level.succ().map_err(ReduceError::Universe)?)
        }
        // An unsolved metavariable is classified by the sort its own type states, which no solution changes: one whose type is `Prop` is a proposition before it is solved, so `@P: Prop, @p: P` makes `p` a bound before `P` is known, and one whose type's quality is open has that quality, for a reader that decides it or takes its own safe answer. A solved one never reaches here, since reduction substitutes its solution. Its type is read at the occurrence, since it may come to a sort only through what the spine gives a binder, as `F(b)` does at `true`. Its level is the one that sort states: the solution is held under it where it is committed, so a former over the metavariable is sized by a level that follows what the metavariable comes to. Read as zero, a list of an open element is small whatever the element is, and a level the list is handed to never learns the element's.
        Subterm::Metavar(metavar) => {
            let stated = match context.metavar_type_at(metavar) {
                Some(type_) => match &*reduce_forced(context, type_)? {
                    Subterm::Sort(Sort { quality, level }) => {
                        Some((context.universes().quality(*quality), level.clone()))
                    }
                    _ => None,
                },
                None => None,
            };
            match stated {
                Some((quality, level)) => Sort { quality, level },
                None => return Err(NoSort::Untyped),
            }
        }
        _ => unreachable!("a type is asked its sort, and every former of one is read above"),
    })
}

/// Whether `type_`, as written, is an application of a declaration that lands in `Prop` — the certifier's rule, `curios-cert`'s `declared_into_prop`, which states why a proposition is known by its head and why only a declaration's word is taken.
pub fn declared_into_prop(
    context: &mut Context,
    binders: &Binders,
    opened: &Opened,
    type_: &Term,
) -> Result<Option<Level>, ReduceError> {
    Ok(declared_sort(context, binders, opened, type_)?
        .and_then(|(quality, level)| quality.is_prop().then_some(level)))
}

/// The quality `type_`, as written, lands in by its head's declaration, where the declaration settles it, `Prop` or `Type`: exact, since no proposition stands where a type is wanted and no type where a proposition is, so nothing reduced is read. `None` where the head is no declaration, or the quality is one its use decides.
pub fn declared_quality(
    context: &mut Context,
    binders: &Binders,
    opened: &Opened,
    type_: &Term,
) -> Result<Option<Quality>, ReduceError> {
    Ok(declared_sort(context, binders, opened, type_)?
        .map(|(quality, _)| quality)
        .filter(|quality| matches!(quality, Quality::Prop | Quality::Type)))
}

/// The sort `type_`, as written, lands in by its head's declaration, its quality read through what is solved: where `type_` is an application of a declaration, a global name with an assumption, a member of the group being elaborated included, since its signature was checked before any body was and reduction reads it where the member is still a slot. `None` where the head is no declaration or what the application has is no sort.
fn declared_sort(
    context: &mut Context,
    binders: &Binders,
    opened: &Opened,
    type_: &Term,
) -> Result<Option<(Quality, Level)>, ReduceError> {
    if let Some(sort) = published_sort(context, type_)? {
        return Ok(Some((sort.quality, sort.level)));
    }
    let Some(Mention::Declaration(name)) = type_.head_name() else {
        return Ok(None);
    };
    let declared = matches!(&**type_, Subterm::Apply(_)) && context.declared_type(&name).is_some();
    if !declared {
        return Ok(None);
    }

    Ok(match synth_neutral(context, binders, opened, type_)? {
        Some(declared) => match &*reduce_forced(context, declared)? {
            Subterm::Sort(Sort { quality, level }) => {
                Some((context.universes().quality(*quality), level.clone()))
            }
            _ => None,
        },
        None => None,
    })
}

/// The sort `type_` stands at where it is written as a definition that publishes the sort of its value ([`curios_core::Definition::value_sort`]): a reference to one, at the universes it states. Read before anything is run, so the value is not walked to learn it. `None` for any other type.
pub fn published_sort(context: &mut Context, type_: &Term) -> Result<Option<Sort>, ReduceError> {
    let (name, universes) = match &**type_ {
        // An instance short of its scheme denotes none of the scheme's instances, and the sort read at it would hold the scheme's own parameters.
        Subterm::Instance(Instance { name, universes })
            if context.states_scheme(name, universes) =>
        {
            (*name, universes)
        }
        _ => return Ok(None),
    };
    let Some(sort) = context.definition_value_sort(&name) else {
        return Ok(None);
    };
    let sort = instantiate_universes(&sort, universes).map_err(ReduceError::Universe)?;

    match sort_from_universe(context, &sort) {
        Ok(sort) => Ok(Some(sort)),
        // What a definition publishes is a sort's own term, written by the checker that read its value's (`value_sort`, `proof_binders.rs`), so one that reads as no sort is a publisher's defect, and no type to be read another way.
        Err(NoSort::Untyped) => panic!(
            "`{}` publishes a sort as the sort of its value",
            name.faithful()
        ),
        Err(NoSort::Refused(refusal)) => Err(refusal),
    }
}

/// Decode a universe term — a kind's codomain, a match's goal, or a synthesized neutral type — into its sort. Distinct from [`sort_of`], which classifies an arbitrary *type*: `from_universe(Prop) = Prop`, whereas `of(Prop) = Type` (the universe `Prop` is itself `Type`-sorted).
///
/// A type only an arm's equation reveals is stuck where that equation is not in force, and gives what stands at it no sort.
fn sort_from_universe(context: &mut Context, universe: &Term) -> Result<Sort, NoSort> {
    let reduced = reduce_forced(context, universe.clone())?;
    Ok(match &*reduced {
        Subterm::Sort(Sort { quality, level }) => Sort {
            quality: context.universes().quality(*quality),
            level: level.clone(),
        },
        _ => return Err(NoSort::Untyped),
    })
}
