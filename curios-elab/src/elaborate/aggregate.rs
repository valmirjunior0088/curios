use {
    super::{FieldSource, check_dependent_fields, park_checking, record_keyword},
    crate::{
        Context, Error, Mode, Occurrence, RecordKeyword, TypedUse, check, check_is_sort, elaborate,
        expect_as, pending, reduce_with, resolved_for_display, stuck_on_metavar, undetermined_type,
    },
    curios_common::{Plicity, position_slot},
    curios_core::{
        Advance, Bound, Build, Entry, Extent, Field, Global, InductType, Level, Proj, Quality,
        Sort, StructType, Subterm, Telescope, Term, Tuple, TupleType, Variant,
        stamp_declaration_instance,
    },
    curios_surface::{Lowered, Node, Transient, WrittenField, WrittenProj, WrittenTuple},
    curios_tracing::profile,
    std::collections::BTreeSet,
};

pub fn elaborate_tuple_type(
    context: &mut Context,
    tt: &TupleType<Lowered>,
    extent: Option<Extent>,
) -> Result<(Term, Term), Error> {
    profile!("aggregate::elaborate_tuple_type");
    // Labels are part of the type's identity and the target of `.label` resolution, so they must be unique and survive the rebuild verbatim (the walk gensyms its binders to keep nested frames collision-free; `relabel` restores the written names afterwards).
    let source_labels = tt.telescope.labels();
    labelled_once(
        source_labels
            .iter()
            .copied()
            .filter(|label| !label.is_empty()),
    )?;

    // One walk, each field type opened once at the binders before it, rather than a recursion reopening the rest per field.
    let mut fields = Vec::new();
    // The level of each field, as typing read it, and the quality of the record they make ([`Sort::join`]).
    let mut levels = Vec::new();
    let mut quality = Quality::Prop;
    // The first field at a quality nothing has solved, for the pair it makes with a second ([`UniverseSolver::note_quality_join`]).
    let mut open: Option<Quality> = None;
    context.with_frame(|context| {
        let mut cursor = tt.telescope.cursor();
        while let Some(Entry { domain: ty, .. }) = cursor.entry() {
            let (field, field_sort) = check_is_sort(context, &ty)?;
            let field_quality = context.universes().quality(field_sort.quality);
            if !field_quality.is_ground() {
                match open {
                    Some(first) if first != field_quality => context
                        .universes_mut()
                        .note_quality_join(first, field_quality, extent),
                    Some(_) => {}
                    None => open = Some(field_quality),
                }
            }
            quality = Sort::join(quality, field_sort.quality);
            levels.push(field_sort.level);
            // A field the text writes is a written binder, read by the fields after it.
            let name = cursor.advance_labelled(|label| context.fresh_from(label));
            // The *rebuilt* field type, as in `elaborate_func_type`.
            context.assume(&name, &field);
            fields.push((name, field));
        }
        Ok::<_, Error>(())
    })?;

    // A tuple type's sort: `Prop` when it has a field and every one is a proposition, so a record of proofs checks against `Prop`, and `Type` otherwise, the unit `{}` at zero. Sized from its fields' sorts as typing read each, as a function type is and for its reason.
    let sort = match fields.is_empty() {
        true => Sort::type_at(Level::zero()),
        false => Sort {
            quality,
            level: Level::max(levels),
        },
    };
    let telescope = Telescope::build(fields, ()).relabel(&source_labels);

    let rebuilt: Term = Subterm::TupleType(TupleType { telescope }).into();

    Ok((rebuilt, sort.term()))
}

/// Hold each of `labels`, those the fields of one tuple are written with, to be written once: a label names one field, in a tuple type and in a literal alike.
fn labelled_once<'l>(labels: impl Iterator<Item = &'l str>) -> Result<(), Error> {
    let mut written = BTreeSet::new();
    for label in labels {
        if !written.insert(label) {
            return Err(Error::duplicate_tuple_label(label.to_string()));
        }
    }

    Ok(())
}

/// A tuple as a literal holds it: its fields, and the label each is written with, `names` being empty where none is.
#[derive(Debug, Clone, Copy)]
pub struct TupleLiteral<'t> {
    pub fields: &'t [Lowered],
    pub names: &'t [Option<String>],
}

/// `term` read as a tuple literal, in the normal form or as written with labels, and `None` for any other term: what every reader asking whether a term is a tuple literal asks.
pub fn tuple_literal(term: &Lowered) -> Option<TupleLiteral<'_>> {
    match &**term {
        Node::Core(Subterm::Tuple(Tuple { fields })) => Some(TupleLiteral { fields, names: &[] }),
        Node::Transient(Transient::Tuple(WrittenTuple { fields, names })) => {
            Some(TupleLiteral { fields, names })
        }
        _ => None,
    }
}

/// Hold a tuple literal of `fields` fields, written with `names`, to the fields of `telescope`, a tuple type's: as many of them, and each label written the one the type has in its place. Reordering is deliberately not supported: in a dependent telescope the written order is the checking order.
pub fn held_to_fields(
    fields: usize,
    names: &[Option<String>],
    telescope: &Telescope<()>,
) -> Result<(), Error> {
    if fields != telescope.len() {
        return Err(Error::tuple_arity_mismatch(telescope.len(), fields));
    }

    let labels = telescope.labels();
    for (position, name) in names.iter().enumerate() {
        let Some(name) = name else { continue };
        let expected_label = *labels
            .get(position)
            .expect("the fields are counted against the type before their labels are read");
        if expected_label != name {
            return Err(Error::tuple_field_name_mismatch(
                name.clone(),
                expected_label.to_string(),
                position,
            ));
        }
    }

    Ok(())
}

/// A tuple of `fields`, written with `names` where it was written with labels and with none otherwise: checked against the expected type's, and rebuilt without them.
pub fn elaborate_tuple(
    context: &mut Context,
    fields: &[Lowered],
    names: &[Option<String>],
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    profile!("aggregate::elaborate_tuple");
    // Asked of every literal before its type is, one that waits for its type among them: a type made from the literal has the labels it is written with.
    labelled_once(names.iter().flatten().map(String::as_str))?;

    let expected = match mode {
        Mode::Check(expected) => expected,
        // Synthesis position: infer each field independently and form the *non-dependent* product. No field type can mention an earlier field (each is inferred in isolation), so the telescope is non-dependent — a dependent Σ-type only ever arises from a checking expectation. This is what lets an un-annotated `let (a, b) = (x, y)` infer `{ typeof x, typeof y }` instead of demanding an annotation. The product is labeled as the literal was: labels are part of a tuple type's identity (see `compare_tuple_type`), so a synthesized `(a = 1, b = true)` must be `{a: Nat, b: Bool}` — the type its projections and any later annotation will be measured against — and not the unlabeled product that would refuse `z.a`.
        Mode::Infer => {
            let mut elaborated = Vec::with_capacity(fields.len());
            let mut field_types = Vec::with_capacity(fields.len());
            for (position, field) in fields.iter().enumerate() {
                let (field, field_type) = elaborate(context, field, Mode::Infer)?;
                elaborated.push(field);
                // `names` is empty for a tuple written with no label, so the label is read by position.
                let name = names.get(position).and_then(|name| name.as_deref());
                field_types.push((context.fresh(name), field_type));
            }
            return Ok((Term::tuple(elaborated), Term::tuple_type(field_types)));
        }
    };

    let reduced = reduce_with(context, &expected.type_)?;
    let type_telescope = match Term::unwrap_or_clone(reduced.clone()) {
        Subterm::TupleType(TupleType { telescope }) => telescope,
        // `()` determines its own type: with no fields there is no dependency for an expectation to supply, so `{}` is the only thing it can be. Parking would wait for information the literal already has. Synthesizing and reconciling solves the metavariable instead. Non-empty literals still park: a dependent telescope can only come from the expectation, so committing to the non-dependent product there would be a guess.
        Subterm::Metavar(_) if fields.is_empty() => {
            let (rebuilt, inferred) = elaborate_tuple(context, fields, names, term, Mode::Infer)?;
            expect_as(context, term, &inferred, &expected)?;
            return Ok((rebuilt, inferred));
        }
        // Not a tuple type *yet*. An expectation stuck on an unsolved metavariable has decided nothing — `Count(?L)`, a description-indexed payload waiting on its index — so refusing here would refuse one step before the turnaround that solves it.
        _ if stuck_on_metavar(context, &reduced) => {
            return park_checking(context, term, &expected);
        }
        _ => {
            // `()` where a universe is expected is the unit value written for the unit type.
            let unit_for_a_type = fields.is_empty() && matches!(&*reduced, Subterm::Sort(_));
            return Err(pending(
                context,
                [&expected.type_, &reduced],
                move |reporting, [expected, reduced]| {
                    Error::not_a_tuple_type(
                        resolved_for_display(reporting, &expected),
                        resolved_for_display(reporting, &reduced),
                        unit_for_a_type,
                    )
                },
            )
            .checked_as(expected.site.as_ref()));
        }
    };

    // The labels are dropped once they are held: the rebuilt literal is name-free.
    held_to_fields(fields.len(), names, &type_telescope)?;

    // A tuple's components are checked at the telescope the tuple type states, of its own making: the slot of no callee.
    let sources: Vec<FieldSource> = fields
        .iter()
        .map(|field| FieldSource::Written(field, None))
        .collect();
    let mut elaborated = Vec::with_capacity(fields.len());
    check_dependent_fields(context, type_telescope, &sources, term, &mut elaborated)?;

    Ok((Term::tuple(elaborated), expected.type_))
}

/// A projection of a slot: elaborated again, as Core is wherever it is handed back, and held to what its head's type is, as the certifier holds it.
pub fn elaborate_proj(context: &mut Context, proj: &Proj<Lowered>) -> Result<(Term, Term), Error> {
    let Proj { head, field } = proj;

    projected(context, head, Sought::Slot(field))
}

/// A projection as it was written at `at`, by a label or a place: resolved against its head's type into the slot it reads, which is recorded where a signature writes it.
pub fn elaborate_written_proj(
    context: &mut Context,
    proj: &WrittenProj,
    at: Option<Extent>,
) -> Result<(Term, Term), Error> {
    let WrittenProj { head, field } = proj;
    let (read, type_) = projected(context, head, Sought::Written(field))?;
    if let Subterm::Proj(Proj {
        field: Field::Struct(structure, slot),
        ..
    }) = &*read
    {
        context.exposes(*structure, *slot, at);
    }

    Ok((read, type_))
}

/// `term`, a projection of a value whose elaboration is in hand, elaborated off it: `head` the value elaborated, `written` its type as written and `head_type` that type reduced, which [`elaborate_proj`] and [`elaborate_written_proj`] would infer the value again for. `None` where `term` is no projection.
pub fn projected_over(
    context: &mut Context,
    term: &Lowered,
    head: Term,
    [written, head_type]: [&Term; 2],
) -> Option<Result<(Term, Term), Error>> {
    let sought = match &**term {
        Node::Core(Subterm::Proj(Proj { field, .. })) => Sought::Slot(field),
        Node::Transient(Transient::Proj(WrittenProj { field, .. })) => Sought::Written(field),
        _ => return None,
    };

    Some(project(context, head, [written, head_type], sought))
}

/// What a projection asks of its head's type: a slot it already names, or a field as it was written.
#[derive(Clone, Copy)]
enum Sought<'a> {
    Slot(&'a Field),
    Written(&'a WrittenField),
}

impl Sought<'_> {
    /// The field as a report names it: a slot or a place by its number, a label as it was written.
    fn named(self) -> String {
        match self {
            Sought::Slot(field) => field.slot().to_string(),
            Sought::Written(WrittenField::Position(position)) => position.to_string(),
            Sought::Written(WrittenField::Label(label)) => label.to_string(),
        }
    }
}

/// `head` elaborated and read for what `sought` asks of its type.
fn projected(context: &mut Context, head: &Lowered, sought: Sought) -> Result<(Term, Term), Error> {
    let (head, written) = elaborate(context, head, Mode::Infer)?;
    let head_type = reduce_with(context, &written)?;

    // A head whose type is still open is refused for its type ([`undetermined_type`]): the term the head is has completed what it awaits, so nothing read later gives it a type.
    project(context, head, [&written, &head_type], sought)
}

/// Read what `sought` asks off `head`, whose type, `written`, has reduced to `head_type`: a tuple's field or a struct's, the struct's privacy enforced here.
fn project(
    context: &mut Context,
    head: Term,
    [written, head_type]: [&Term; 2],
    sought: Sought,
) -> Result<(Term, Term), Error> {
    // Both tuples and structs project, a slot of the field telescope: the tuple type's own, or the struct's as declared, whose one field read is instantiated below. A struct additionally enforces representation privacy here.
    let (index, structure) = match &**head_type {
        Subterm::TupleType(TupleType { telescope }) => {
            (slot(telescope, sought, None, head_type)?, None)
        }
        Subterm::StructType(StructType { name, .. }) => {
            let Some(struct_decl) = context.struct_decl(name) else {
                return Err(Error::unknown_declaration(*name));
            };

            // The use-site module is the one the enclosing item is declared in (`Context::island`, set per item by `elaborate_declarations_suffix`). A private representation is transparent within its declaring module's subtree, so the check is containment, not equality: the declaring module and its descendants may open it, its ancestors and siblings may not.
            if context.closed_representation(name, struct_decl.rep_public) {
                return Err(Error::private_field(*name, sought.named()));
            }

            let structure = Some((*name, record_keyword(context, name)));
            let index = slot(struct_decl.fields(), sought, structure, head_type)?;
            if let Sought::Written(WrittenField::Label(label)) = sought {
                context.resolved_label(label, *name);
            }

            (index, Some(*name))
        }
        _ => {
            let used = TypedUse::Field(sought.named());
            if let Some(undetermined) = undetermined_type(context, &head, head_type, used) {
                return Err(undetermined);
            }
            let label = match sought {
                Sought::Written(WrittenField::Label(label)) => Some(label.to_string()),
                Sought::Slot(_) | Sought::Written(WrittenField::Position(_)) => None,
            };
            return Err(pending(
                context,
                [written, head_type],
                move |reporting, [written, head_type]| {
                    let written = resolved_for_display(reporting, &written);
                    let head_type = resolved_for_display(reporting, &head_type);
                    match label {
                        Some(label) => Error::no_field_to_read(written, head_type, label),
                        None => Error::not_a_tuple(written, head_type),
                    }
                },
            ));
        }
    };

    // The slot of what the head's type is: a tuple's, or the structure's by name, whatever form the field arrived in.
    let field = match structure {
        Some(structure) => Field::Struct(structure, index),
        None => Field::Tuple(index),
    };
    // A struct's one field at the head type's universes and parameters, and no other.
    let field_type = match &**head_type {
        Subterm::StructType(StructType {
            name,
            universes,
            params,
        }) => context
            .struct_facet(name, universes, |at| at.field_type(params, &head, &field))
            .expect("the declaration was read above")?,
        Subterm::TupleType(TupleType { telescope }) => telescope.field_type_from(&head, &field),
        _ => unreachable!("a projection's head type is a tuple's or a struct's"),
    }
    .expect("index in range");

    Ok((Term::from(Subterm::Proj(Proj { head, field })), field_type))
}

/// The slot `sought` names in `telescope`, a field telescope as written of the structure `structure`, by its name and the word that declares it, or of a tuple where it names none, or the refusal of a field it has no slot for.
///
/// A slot names its own, where it is a slot of what the head is a value of, `head_type`: a tuple's of a tuple, a structure's of that structure, as the certifier holds it. A label and a written position each resolve to their slot here, and the projection is rebuilt as the slot — nothing below elaboration ever sees either. A label's lookup is unambiguous because duplicate labels are rejected when the tuple type itself elaborates. A position counts the plain fields: a hidden one takes none, and is reached by its label or not at all.
fn slot(
    telescope: &Telescope<()>,
    sought: Sought,
    structure: Option<(Global, RecordKeyword)>,
    head_type: &Term,
) -> Result<usize, Error> {
    let index = match sought {
        Sought::Slot(field) => {
            let named = match field {
                Field::Tuple(_) => None,
                Field::Struct(named, _) => Some(*named),
            };
            if named != structure.map(|(name, _)| name) {
                return Err(Error::not_a_slot_of(named, head_type.clone()));
            }
            field.slot()
        }
        Sought::Written(WrittenField::Position(position)) => {
            match position_slot(telescope.members().map(|(mark, _)| mark), *position) {
                Some(slot) => slot,
                // Out of the plain fields, which are the ones a reader counts.
                None => {
                    let plain = telescope
                        .members()
                        .filter(|(mark, _)| *mark == Plicity::Explicit)
                        .count();
                    return Err(Error::tuple_index_out_of_bounds(*position, plain));
                }
            }
        }
        Sought::Written(WrittenField::Label(label)) => {
            match telescope
                .members()
                .position(|(_, hint)| hint.unwrap_or_default() == label.as_str())
            {
                Some(index) => index,
                None => {
                    // The fields a program can name: a positional field and a concept's superclass edge have no label.
                    let available = telescope
                        .labels()
                        .iter()
                        .filter(|label| !label.is_empty())
                        .map(|label| label.to_string())
                        .collect();
                    let label = label.to_string();
                    return Err(match structure {
                        Some((name, keyword)) => Error::unknown_struct_field(
                            name, keyword, label, None, available, false,
                        ),
                        None => Error::unknown_tuple_label(label, available),
                    });
                }
            }
        }
    };

    // A walk to the slot, where a count would walk every field.
    if telescope.entry_type(index).is_none() {
        return Err(Error::tuple_index_out_of_bounds(index, telescope.len()));
    }

    Ok(index)
}

/// Check `args` pointwise against the dependent telescope `signature` — each arg under the earlier ones — collecting the rebuilt args and returning the telescope's terminal, opened at those args. The caller checks arity first; the arity error differs by site. The given-args counterpart to `check_telescope_entries`.
///
/// Each entry is opened at the args before it as they elaborated, not as they were written: `a: A` after `A: Type` is checked at the type the elaborated `A` states, which is the one every reader of the rebuilt args reads.
pub fn check_args_against<B: Bound>(
    context: &mut Context,
    signature: Telescope<B>,
    args: &[Lowered],
) -> Result<(Vec<Term>, B), Error> {
    assert_eq!(
        signature.len(),
        args.len(),
        "a caller checks a telescope's arity before its arguments"
    );

    signature.walk_producing(|index, _, ty| check(context, &args[index], ty))
}

/// Type an intrinsic inductive type against its registry entry: the parameters are checked pointwise (dependently) through the declaration's arity, then the indices through the telescope that arity terminates in, and the whole node is a `Type`. `extent` is where the node is written, which a fresh instance of the family's scheme is an occurrence at.
pub fn elaborate_induct_type(
    context: &mut Context,
    ut: &InductType<Lowered>,
    extent: Option<Extent>,
) -> Result<(Term, Term), Error> {
    let InductType {
        name,
        universes: written_universes,
        params,
        indices,
    } = ut;

    // The facets a family's type reads, and no constructor: a family of many cases is typed in its arity's size.
    let Some((universe_context, arity, result_sort)) = context.induct_decl(name).map(|decl| {
        (
            decl.universe_context().clone(),
            decl.arity().clone(),
            decl.result_sort().clone(),
        )
    }) else {
        return Err(Error::unknown_declaration(*name));
    };
    let (arity, result_sort, universes) = if written_universes.is_empty() {
        let occurrence = Occurrence {
            instantiated: *name,
            extent,
        };
        let (arity, universes) =
            context.instantiate_universe_bound(&universe_context, &arity, occurrence)?;
        let result_sort = result_sort.at(&universes).map_err(Error::from)?;
        (arity, result_sort, universes)
    } else {
        let (arity, result_sort) = context
            .induct_facet(name, written_universes, |at| {
                Ok((at.arity()?, at.result_sort()?))
            })
            .expect("the declaration was read above")?;
        (arity, result_sort, written_universes.clone())
    };

    if params.len() != arity.len() {
        return Err(Error::wrong_number_of_arguments(arity.len(), params.len()));
    }

    // The parameters against the arity, then the indices against the telescope it terminates in — already scoped under the parameters just checked.
    let (elaborated_params, index_telescope) = check_args_against(context, arity, params)?;

    if indices.len() != index_telescope.len() {
        return Err(Error::wrong_number_of_arguments(
            index_telescope.len(),
            indices.len(),
        ));
    }

    let (elaborated_indices, ()) = check_args_against(context, index_telescope, indices)?;

    Ok((
        Term::induct_type_at(*name, universes, elaborated_params, elaborated_indices),
        result_sort.term(),
    ))
}

/// Type an intrinsic constructor value against its registry signature: the instantiated parameters and the payload are checked through the case's whole signature ([`InductDecl::signature`](curios_core::InductDecl::signature)), whose terminal gives the constructed `InductType`. `extent` is where the node is written, as [`elaborate_induct_type`] takes it.
pub fn elaborate_variant(
    context: &mut Context,
    uc: &Variant<Lowered>,
    extent: Option<Extent>,
) -> Result<(Term, Term), Error> {
    let Variant {
        name,
        universes: written_universes,
        params,
        tag,
        payload,
    } = uc;

    // The facets a construction reads — who may construct, and its one constructor — and none of the family's other cases.
    let Some((rep_public, universe_context, signature)) = context.induct_decl(name).map(|decl| {
        (
            decl.rep_public(),
            decl.universe_context().clone(),
            decl.constructor(tag).map(|case| decl.signature(case)),
        )
    }) else {
        return Err(Error::unknown_declaration(*name));
    };

    if context.closed_representation(name, rep_public) {
        return Err(Error::private_representation(*name));
    }

    let Some(signature) = signature else {
        return Err(Error::match_case_missing(*name, tag.to_string()));
    };
    let (signature, universes) = if written_universes.is_empty() {
        let occurrence = Occurrence {
            instantiated: *name,
            extent,
        };
        context.instantiate_universe_bound(&universe_context, &signature, occurrence)?
    } else {
        let signature = context
            .induct_facet(name, written_universes, |at| {
                at.signature(tag).expect("the constructor was read above")
            })
            .expect("the declaration was read above")?;
        (signature, written_universes.clone())
    };

    let args: Vec<Lowered> = params.iter().chain(payload.iter()).cloned().collect();

    if args.len() != signature.len() {
        return Err(Error::wrong_number_of_arguments(
            signature.len(),
            args.len(),
        ));
    }

    let (elaborated, targets) = check_args_against(context, signature, &args)?;

    // The constructed type, rebuilt from the targets the signature states and what the declaration already fixes: this family, at the parameters this occurrence supplied.
    let output = stamp_declaration_instance(
        &Term::induct_type_at(
            *name,
            universes.clone(),
            elaborated[..params.len()].iter().cloned(),
            targets,
        ),
        &BTreeSet::from([*name]),
        &universes,
    );
    let rebuilt = Term::variant_at(
        *name,
        universes,
        elaborated[..params.len()].iter().cloned(),
        tag.clone(),
        elaborated[params.len()..].iter().cloned(),
    );

    Ok((rebuilt, output))
}
