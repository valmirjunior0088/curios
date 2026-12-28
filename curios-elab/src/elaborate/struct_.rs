use {
    super::{
        SlotPositions, check_args_against, check_part, insert_implicit_argument, is_placeholder,
    },
    crate::{
        Context, Error, Expectation, Mode, Occurrence, OpenedBy, RecordKeyword,
        attempt_witness_goal, check, elaborate, expect_as, is_prop, reduce_with,
        resolve_witness_goal,
    },
    curios_common::{Plicity, Symbol},
    curios_core::{
        ArgumentSite, Build, CalleeId, Entry, Extent, Global, Mention, Probe, Struct, StructDecl,
        StructType, Subterm, Telescope, Term, UniverseContext, Universes, WitnessOrigin,
        WitnessRole,
    },
    curios_surface::{EntryLabel, Lowered, StructEntry, WrittenStruct},
    curios_tracing::profile,
    std::collections::BTreeSet,
};

fn instantiate_struct_decl(
    context: &mut Context,
    struct_decl: StructDecl,
    universes: Option<&Universes>,
    occurrence: Occurrence,
) -> Result<(StructDecl, Universes), Error> {
    let (arity, universes) = match universes {
        Some(universes) => (
            struct_decl
                .universe_context
                .read_at(&struct_decl.arity, universes)?,
            universes.clone(),
        ),
        None => context.instantiate_universe_bound(
            &struct_decl.universe_context,
            &struct_decl.arity,
            occurrence,
        )?,
    };
    let result_sort = struct_decl
        .result_sort
        .at(&universes)
        .map_err(Error::from)?;
    Ok((
        StructDecl {
            universe_context: UniverseContext::empty(),
            arity,
            result_sort,
            rep_public: struct_decl.rep_public,
            polarities: struct_decl.polarities,
            variances: struct_decl.variances,
        },
        universes,
    ))
}

/// Type a struct type against its registry entry: the parameters are checked pointwise (dependently) through the parameter telescope, and the whole node is a `Type`. The struct analogue of `elaborate_induct_type`, with no indices.
///
/// An *empty* parameter list on a parameterized struct is the inferred-head form (the type struct destructuring gives its temp): mint one fresh metavariable per declared parameter, exactly as the bare-name struct literal does (`elaborate_struct`), so the head can be solved by unification against the scrutinee's type.
pub fn elaborate_struct_type(
    context: &mut Context,
    st: &StructType<Lowered>,
    term: &Lowered,
) -> Result<(Term, Term), Error> {
    let StructType {
        name,
        universes,
        params,
    } = st;

    // The facets a structure's type reads, and no field: a structure of many fields is typed in its parameters' size.
    let Some((universe_context, written, written_sort)) = context.struct_decl(name).map(|decl| {
        (
            decl.universe_context.clone(),
            decl.arity.prefix(),
            decl.result_sort.clone(),
        )
    }) else {
        return Err(match context.declared_type(name) {
            Some(found) => Error::not_a_struct_type(found.clone()),
            None => {
                context.withheld_name(*name)?;
                Error::unknown_declaration(*name)
            }
        });
    };
    let (parameters, result_sort, universes) = if universes.is_empty() {
        let occurrence = Occurrence {
            instantiated: *name,
            extent: term.extent(),
        };
        let (parameters, universes) =
            context.instantiate_universe_bound(&universe_context, &written, occurrence)?;
        let result_sort = written_sort.at(&universes).map_err(Error::from)?;
        (parameters, result_sort, universes)
    } else {
        let (parameters, result_sort) = context
            .struct_facet(name, universes, |at| {
                Ok((at.parameters()?, at.result_sort()?))
            })
            .expect("the declaration was read above")?;
        (parameters, result_sort, universes.clone())
    };
    let param_count = parameters.len();

    if params.is_empty() && param_count != 0 {
        let mut cursor = parameters.cursor();
        let mut positions = SlotPositions::default();
        while let Some(Entry {
            mark: plicity,
            hint,
            domain: ty,
            ..
        }) = cursor.entry()
        {
            let position = positions.next(plicity);
            let proposition = is_prop(context, &ty).probed()?.unwrap_or(false);
            let (_, arg) = context.fresh_metavar(
                ty,
                term.extent(),
                ArgumentSite {
                    callee: CalleeId::Function(Mention::Declaration(*name)),
                    parameter: hint.map(Symbol::new),
                    plicity,
                    position,
                },
                proposition,
                None,
            );
            cursor.advance(arg);
        }
        return Ok((
            Term::struct_type_at(*name, universes, cursor.into_args()),
            result_sort.term(),
        ));
    }

    if params.len() != param_count {
        return Err(Error::struct_arity_mismatch(
            *name,
            param_count,
            params.len(),
        ));
    }

    let (elaborated, ()) = check_args_against(context, parameters, params)?;

    Ok((
        Term::struct_type_at(*name, universes, elaborated),
        result_sort.term(),
    ))
}

/// Where one field position's value comes from: a written term to check, or — for a hidden field with no written fill — what a call's omitted argument of that mark is filled with, at the position's instantiated type: a witness goal for a concept's `use`-marked field, an inferred value or a discharged bound for an `@` field.
pub enum FieldSource<'a> {
    /// A written term, beside the slot of the structure it fills, where it fills one: a record literal's field does, a tuple's component is of the tuple type's own making.
    Written(&'a Lowered, Option<ArgumentSite>),
    /// An unfilled `@` position, filled as a call's omitted `@` argument is ([`insert_implicit_argument`]): by unification, by reduction to truth, or from the facts in scope, and reported as that argument is where nothing fills it. `label` is the field's, empty where it has none.
    Infer {
        func: CalleeId,
        label: String,
        position: usize,
    },
    /// An unfilled `use` position: a superclass edge the literal left to resolution. `edge` names the concept edged to rather than a field label, because the field is anonymous — there is no label to carry, and the edge is what a reader needs.
    Resolve {
        func: CalleeId,
        edge: Option<Global>,
    },
}

/// The slot of the structure `name` a literal's field at `position` fills: the field by its label, and its place among the fields of its mark.
fn field_site(name: Global, label: &str, slots: &[Plicity], position: usize) -> ArgumentSite {
    let plicity = slots[position];
    ArgumentSite {
        callee: CalleeId::Structure(name),
        parameter: (!label.is_empty()).then(|| Symbol::new(label)),
        plicity,
        position: slots[..position]
            .iter()
            .filter(|earlier| **earlier == plicity)
            .count(),
    }
}

/// Check each positional field against its type in a dependent field telescope, pushing the elaborated fields onto `elaborated`. Shared by struct and tuple literal elaboration. The rest of the telescope is opened with the *elaborated* field, not the raw surface term: the elaborated form carries label projections rebuilt positionally (and implicits inserted), whereas a raw `Field::Label` substituted into a later field type would panic once that type is reduced (e.g. `Io(b.A)` arising from a field typed `Io(A)` in `{ A : Type, t : Io(A) }`). A `Resolve` source, a dictionary's superclass, mints a witness metavariable and resolves its goal where it stands ([`resolve_witness_goal`]), anchored at `origin`, and the metavariable threads the telescope like any elaborated field.
pub fn check_dependent_fields(
    context: &mut Context,
    tele: Telescope<()>,
    sources: &[FieldSource],
    origin: &Lowered,
    elaborated: &mut Vec<Term>,
) -> Result<(), Error> {
    profile!("struct::check_dependent_fields");
    // One walk, each field type opened once at every field before it: reopening the rest after each field would rewrite every later type, whose metavariable spines name every earlier field, and make a long literal cubic.
    let (fields, ()) = tele.walk_producing(|index, _, ty| match &sources[index] {
        FieldSource::Written(field, site) => check_part(
            context,
            field,
            Expectation {
                site: site.clone(),
                ..Expectation::own(ty)
            },
            &BTreeSet::new(),
        ),
        FieldSource::Infer {
            func,
            label,
            position,
        } => insert_implicit_argument(
            context,
            &ty,
            (!label.is_empty()).then_some(label.as_str()),
            func,
            origin,
            *position,
        ),
        FieldSource::Resolve { func, edge } => {
            let provenance = WitnessOrigin {
                func: func.clone(),
                role: edge.map(WitnessRole::Superclass),
            };
            let (id, metavar) =
                context.fresh_witness_metavar(ty.clone(), origin.extent(), provenance.clone());
            resolve_witness_goal(context, id, &ty, provenance, origin)?;
            Ok(metavar)
        }
    })?;

    elaborated.extend(fields);
    Ok(())
}

/// Type a struct value in its normal form against its registry entry: every slot of the field telescope in order, each under its slot's mark, as elaboration rebuilds a literal and the compiler builds one whole, so it is elaborated again unchanged. The struct's `name` makes it self-describing, so this synthesizes (like `elaborate_variant`, not the purely-checked `elaborate_tuple`).
pub fn elaborate_struct(
    context: &mut Context,
    s: &Struct<Lowered>,
    term: &Lowered,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let Struct {
        name,
        universes,
        params,
        fields,
    } = s;

    let stated = (!universes.is_empty()).then_some(universes);
    let (struct_decl, universes) = literal_head(context, name, stated, params, term)?;
    let resolved = resolve_struct_params(context, name, &struct_decl, params, term)?;
    seed_struct_expectation(context, name, &universes, &resolved, term, mode)?;
    let field_telescope = struct_decl.fields_at(&resolved);
    let slots = field_telescope.marks();
    if fields.len() != slots.len() {
        return Err(Error::wrong_number_of_fields(
            *name,
            record_keyword(context, name),
            slots.len(),
            fields.len(),
            Vec::new(),
        ));
    }
    let filled = fields
        .iter()
        .zip(&slots)
        .map(|(field, mark)| said(context, *mark, field))
        .collect::<Vec<_>>();

    struct_fields(
        context,
        name,
        &universes,
        resolved,
        field_telescope,
        &filled,
        term,
    )
}

/// Type a struct literal as it was written against its registry entry: the parameters come from the written head — a bare-name head mints one fresh metavariable per parameter, solved by the field checks (and, in `Check` mode, the `expect` turnaround unifying the result `StructType` against the expected type) — and each entry fills the field it names ([`placed_members`]), checked in declaration order through the (dependent) field telescope.
pub fn elaborate_written_struct(
    context: &mut Context,
    literal: &WrittenStruct,
    term: &Lowered,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let elaborated = written_struct_entries(context, literal, term, mode)?;
    // What each stated label names, once every entry has met its field. A bare name is the variable it reads as well, which is what an editor is answered there.
    for (entry, _) in &literal.entries {
        if let StructEntry::Field(label) | StructEntry::Implicit(label) = entry
            && let Some(label) = label.stated()
        {
            context.resolved_label(label, literal.name);
        }
    }
    context.opens(literal.name, OpenedBy::Building, term.extent());

    Ok(elaborated)
}

/// [`elaborate_written_struct`]'s literal, its entries met with the fields they fill.
fn written_struct_entries(
    context: &mut Context,
    literal: &WrittenStruct,
    term: &Lowered,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let WrittenStruct {
        name,
        params,
        spread,
        entries,
    } = literal;

    let (struct_decl, universes) = literal_head(context, name, None, params, term)?;
    if entries
        .iter()
        .any(|(entry, _)| matches!(entry, StructEntry::Use))
        && context.concept(name).is_none()
    {
        return Err(Error::use_entry_outside_concept(*name));
    }

    // A `..base` spread takes its own path: the base is let-bound in a fresh frame and every unwritten position copies from it.
    if let Some(base) = spread {
        return elaborate_struct_spread(
            context,
            &struct_decl,
            &universes,
            literal,
            base,
            term,
            mode,
        );
    }

    let resolved = resolve_struct_params(context, name, &struct_decl, params, term)?;
    seed_struct_expectation(context, name, &universes, &resolved, term, mode)?;
    let field_telescope = struct_decl.fields_at(&resolved);

    let filled = filled_fields(context, name, &field_telescope, entries)?;

    struct_fields(
        context,
        name,
        &universes,
        resolved,
        field_telescope,
        &filled,
        term,
    )
}

/// The declaration a literal's head `name` names, instantiated at `universes` where it states them and at fresh levels otherwise, once the literal is held to its privacy and to the count of `params`.
fn literal_head(
    context: &mut Context,
    name: &Global,
    universes: Option<&Universes>,
    params: &[Lowered],
    term: &Lowered,
) -> Result<(StructDecl, Universes), Error> {
    let Some(struct_decl) = context.struct_decl(name).cloned() else {
        return Err(match context.declared_type(name) {
            Some(found) => Error::not_a_struct_type(found.clone()),
            None => {
                context.withheld_name(*name)?;
                Error::unknown_declaration(*name)
            }
        });
    };
    let occurrence = Occurrence {
        instantiated: *name,
        extent: term.extent(),
    };
    let (struct_decl, universes) =
        instantiate_struct_decl(context, struct_decl, universes, occurrence)?;

    // Construction privacy: a private-representation struct may be built only within its declaring module's subtree. Checked here (alongside projection privacy in `elaborate_proj`) via `island`, set per item by `elaborate_definitions_suffix`.
    if context.closed_representation(name, struct_decl.rep_public) {
        return Err(Error::private_representation(*name));
    }

    // A written-but-wrong parameter count is an error; an *empty* list is the bare-name head, which mints one fresh metavariable per parameter.
    if !params.is_empty() && params.len() != struct_decl.param_count() {
        return Err(Error::struct_arity_mismatch(
            *name,
            struct_decl.param_count(),
            params.len(),
        ));
    }

    Ok((struct_decl, universes))
}

/// `field`, written for a field of `mark`, or `None` where it says nothing: a hidden field written `_`, which is filled as one left out is.
fn said<'w>(context: &Context, mark: Plicity, field: &'w Lowered) -> Option<&'w Lowered> {
    (mark == Plicity::Explicit || !is_placeholder(context, field)).then_some(field)
}

/// What the entries `entries` of a literal of `name` write for each field of `fields`, and `None` for a field none of them says anything of.
fn filled_fields<'w>(
    context: &Context,
    name: &Global,
    fields: &Telescope<()>,
    entries: &'w [(StructEntry, Lowered)],
) -> Result<Vec<Option<&'w Lowered>>, Error> {
    let written = entries
        .iter()
        .map(|(entry, field)| {
            let (mark, label) = match entry {
                StructEntry::Field(label) => (Plicity::Explicit, label),
                StructEntry::Implicit(label) => (Plicity::Implicit, label),
                StructEntry::Use => (Plicity::Witness, &EntryLabel::Absent),
            };

            (mark, label, field.extent())
        })
        .collect::<Vec<_>>();
    let placed = placed_members(name, record_keyword(context, name), fields, &written)?;
    let marks = fields.marks();
    let mut filled = vec![None; marks.len()];
    for (slot, (_, field)) in placed.into_iter().zip(entries) {
        filled[slot] = said(context, marks[slot], field);
    }

    Ok(filled)
}

/// The value of `name` at `universes` and `resolved` holding what `filled` writes for each field of `field_telescope`, checked in its order.
fn struct_fields(
    context: &mut Context,
    name: &Global,
    universes: &Universes,
    resolved: Vec<Term>,
    field_telescope: Telescope<()>,
    filled: &[Option<&Lowered>],
    term: &Lowered,
) -> Result<(Term, Term), Error> {
    // A structure's `@` fields and a concept's `use`-marked (superclass) fields are the hidden slots of the field telescope. One left out is filled as a call's omitted argument of its mark is: an edge by witness resolution, an `@` field by inference. The check order is telescope order.
    let slots = field_telescope.marks();
    // The concept each `use` position edges to is kept beside it rather than dropped: an unfilled position becomes a resolution goal, and that goal's provenance is the one place the superclass can be named as itself.
    let use_positions: Vec<(usize, Global)> = match context.concept(name) {
        Some(concept) => concept.edges(&field_telescope),
        None => Vec::new(),
    };

    let labels = field_telescope.labels();
    let sources = filled
        .iter()
        .zip(&slots)
        .enumerate()
        .map(|(position, (written, slot))| {
            Ok(match (written, slot) {
                (Some(field), _) => FieldSource::Written(
                    field,
                    Some(field_site(*name, labels[position], &slots, position)),
                ),
                (None, Plicity::Explicit) => {
                    let plain =
                        || (0..slots.len()).filter(|slot| slots[*slot] == Plicity::Explicit);
                    let missing = plain().filter(|slot| filled[*slot].is_none());

                    return Err(Error::wrong_number_of_fields(
                        *name,
                        record_keyword(context, name),
                        plain().count(),
                        plain().filter(|slot| filled[*slot].is_some()).count(),
                        missing
                            .filter(|slot| !labels[*slot].is_empty())
                            .map(|slot| labels[slot].to_string())
                            .collect(),
                    ));
                }
                (None, Plicity::Implicit) => inferred_field(name, &labels, &slots, position),
                // A `use` position is an anonymous superclass field, so the provenance names the concept it *edges to* rather than reaching for a label, which it does not have; the report spells it where its reader stands.
                (None, Plicity::Witness) => FieldSource::Resolve {
                    func: CalleeId::Function(Mention::Declaration(*name)),
                    edge: use_positions
                        .iter()
                        .find(|(index, _)| *index == position)
                        .map(|(_, edge)| *edge),
                },
            })
        })
        .collect::<Result<Vec<_>, Error>>()?;

    let mut elaborated = Vec::with_capacity(sources.len());
    check_dependent_fields(context, field_telescope, &sources, term, &mut elaborated)?;

    Ok((
        Term::struct_at(*name, universes.clone(), resolved.clone(), elaborated),
        Term::struct_type_at(*name, universes.clone(), resolved),
    ))
}

/// The source of the `@` field at `position` of the fields of `name` where nothing is written for it: inferred, and named as the hidden field it is.
fn inferred_field<'a>(
    name: &Global,
    labels: &[&str],
    slots: &[Plicity],
    position: usize,
) -> FieldSource<'a> {
    FieldSource::Infer {
        func: CalleeId::Structure(*name),
        label: labels[position].to_string(),
        position: slots[..position]
            .iter()
            .filter(|earlier| **earlier == Plicity::Implicit)
            .count(),
    }
}

/// One member written where a structure's or a concept's fields are met: its mark, what it says of its field, and where it was written.
pub type WrittenMember<'w> = (Plicity, &'w EntryLabel, Option<Extent>);

/// The slot, of the fields `fields` of `name`, each of the `written` members stands for, in the order they are written: what a literal's entries, an update's and a pattern's are all read by. Where a site leaves a field out, what becomes of it is the site's to say.
///
/// A member stands for the field it names, by the label it states or the bare name it is, under that field's own mark. Two have no name to go by: the one plain field of a structure that gives it none is what a plain member stating no label stands for, and a `use` member stands for the next superclass field ahead of the field the next named member stands for.
///
/// Each stands past the one before it, so the order written is the declared order, which in a dependent telescope is the order the fields are checked in.
pub fn placed_members(
    name: &Global,
    keyword: RecordKeyword,
    fields: &Telescope<()>,
    written: &[WrittenMember],
) -> Result<Vec<usize>, Error> {
    let slots = fields.marks();
    let labels = fields.labels();
    let mut plain = (0..slots.len()).filter(|slot| slots[*slot] == Plicity::Explicit);
    let unnamed = match (plain.next(), plain.next()) {
        (Some(slot), None) if labels[slot].is_empty() => Some(slot),
        _ => None,
    };
    // The slot a plain or an `@` member stands for, wherever it is written: looked for from the slot `from` on and then ahead of it, so members written in order are placed in one pass over the slots.
    let named = |from: usize, mark: Plicity, label: &EntryLabel| match label {
        EntryLabel::Bare(_) | EntryLabel::Absent
            if mark == Plicity::Explicit && unnamed.is_some() =>
        {
            unnamed
        }
        label => label.named().and_then(|label| {
            (from..slots.len())
                .chain(0..from)
                .find(|slot| slots[*slot] == mark && label.as_str() == labels[*slot])
        }),
    };

    let mut next = 0;
    let mut placed = Vec::with_capacity(written.len());
    for (member, (mark, label, at)) in written.iter().enumerate() {
        let found = match mark {
            Plicity::Witness => {
                let ahead_of = written[member + 1..]
                    .iter()
                    .find(|(mark, ..)| *mark != Plicity::Witness)
                    .and_then(|(mark, label, _)| named(next, *mark, label))
                    .unwrap_or(slots.len());

                (next..ahead_of)
                    .find(|slot| slots[*slot] == Plicity::Witness)
                    .ok_or_else(|| Error::hidden_member_without_slot(*mark))
            }
            Plicity::Explicit | Plicity::Implicit => {
                match (named(next, *mark, label), label.named()) {
                    (Some(slot), _) if slot >= next => Ok(slot),
                    (Some(slot), _) => Err(Error::field_out_of_order(
                        *name,
                        keyword,
                        (Some(slot) != unnamed).then(|| spelled(*mark, labels[slot])),
                        written_fields(&labels, &slots),
                        placed.contains(&slot),
                    )),
                    (None, None) => Err(Error::unnamed_field(
                        *name,
                        keyword,
                        *mark,
                        written_fields(&labels, &slots),
                    )),
                    (None, Some(word)) => Err(mismarked(name, &labels, &slots, *mark, word)
                        .unwrap_or_else(|| {
                            Error::unknown_struct_field(
                                *name,
                                keyword,
                                spelled(*mark, word),
                                label.stated().is_none().then(|| word.to_string()),
                                written_fields(&labels, &slots),
                                unnamed.is_some(),
                            )
                        })),
                }
            }
        };
        let slot = found.map_err(|refused| {
            refused.at_opt(label.named().and_then(|label| label.at.0).or(*at))
        })?;
        placed.push(slot);
        next = slot + 1;
    }

    Ok(placed)
}

/// What an author writes ahead of each plain field of `fields`, in order: its name, and nothing where a structure's one plain field has none.
pub fn plain_labels(fields: &Telescope<()>) -> Vec<EntryLabel> {
    fields
        .labels()
        .into_iter()
        .zip(fields.marks())
        .filter(|(_, mark)| *mark == Plicity::Explicit)
        .map(|(label, _)| match label.is_empty() {
            true => EntryLabel::Absent,
            false => EntryLabel::Stated(label.into()),
        })
        .collect()
}

/// The refusal of a member written by `label` under the mark `mark`, where `label` names a field of the other mark: a hidden field written as a plain one, or a plain field under `@`.
fn mismarked(
    name: &Global,
    labels: &[&str],
    slots: &[Plicity],
    mark: Plicity,
    written: &str,
) -> Option<Error> {
    let declared = |marked: Plicity| {
        labels
            .iter()
            .zip(slots)
            .any(|(label, slot)| *slot == marked && *label == written)
    };
    match mark {
        Plicity::Explicit if declared(Plicity::Implicit) => {
            Some(Error::hidden_field_unmarked(*name, written.to_string()))
        }
        Plicity::Implicit if declared(Plicity::Explicit) => {
            Some(Error::plain_field_marked(*name, written.to_string()))
        }
        _ => None,
    }
}

/// What `name` is declared as, a structure or a concept: what a refusal of its entries calls them.
pub fn record_keyword(context: &Context, name: &Global) -> RecordKeyword {
    match context.concept(name) {
        Some(_) => RecordKeyword::Concept,
        None => RecordKeyword::Struct,
    }
}

/// A member's label as it is written, a hidden one under its mark.
fn spelled(mark: Plicity, label: &str) -> String {
    match mark {
        Plicity::Explicit => label.to_string(),
        _ => format!("@{label}"),
    }
}

/// The labelled fields in order as a literal and a pattern write them, a hidden one under its mark: what a refusal lists of them.
pub fn written_fields(labels: &[&str], slots: &[Plicity]) -> Vec<String> {
    labels
        .iter()
        .zip(slots)
        .filter(|(label, _)| !label.is_empty())
        .map(|(label, slot)| match slot {
            Plicity::Explicit => label.to_string(),
            Plicity::Implicit => format!("@{label}"),
            Plicity::Witness => format!("use {label}"),
        })
        .collect()
}

/// Resolve a struct literal's head parameters, threading the (dependent) parameter telescope so each minted metavariable is born at its binder's instantiated type: written arguments are checked, omitted ones minted fresh.
///
/// An omitted `use` parameter is a witness slot, as it is where the type former is applied without it: resolution finds the dictionary once the parameters it is keyed on are known, and an expected type that already names one settles the slot by unification first.
pub fn resolve_struct_params(
    context: &mut Context,
    name: &Global,
    struct_decl: &StructDecl,
    params: &[Lowered],
    term: &Lowered,
) -> Result<Vec<Term>, Error> {
    let mut written = params.iter();
    let mut positions = SlotPositions::default();
    let mut cursor = struct_decl.arity.cursor();
    while let Some(Entry {
        mark: plicity,
        hint,
        domain: ty,
        ..
    }) = cursor.entry()
    {
        let position = positions.next(plicity);
        let arg = match written.next() {
            Some(arg) => check(context, arg, ty.clone())?,
            None if plicity == Plicity::Witness => {
                let provenance = WitnessOrigin {
                    func: CalleeId::Function(Mention::Declaration(*name)),
                    role: Some(WitnessRole::Premise(position)),
                };
                let (id, metavar) =
                    context.fresh_witness_metavar(ty.clone(), term.extent(), provenance.clone());
                attempt_witness_goal(context, id, &ty, provenance, term)?;
                metavar
            }
            None => {
                let proposition = is_prop(context, &ty).probed()?.unwrap_or(false);
                context
                    .fresh_metavar(
                        ty.clone(),
                        term.extent(),
                        ArgumentSite {
                            callee: CalleeId::Function(Mention::Declaration(*name)),
                            parameter: hint.map(Symbol::new),
                            plicity,
                            position,
                        },
                        proposition,
                        None,
                    )
                    .1
            }
        };
        cursor.advance(arg);
    }
    Ok(cursor.into_args())
}

/// Seed omitted parameters from the checking expectation *before* the fields elaborate: a field checked against a type carrying an unsolved parameter metavariable can strand flex-flex constraints (e.g. a `match` tail's goal against `Result(Str, {Nat, ?P})`) that nothing wakes. Only a same-named struct expectation seeds — anything else falls through to the dispatch-level `expect`, preserving implicit insertion and the ordinary mismatch diagnostics.
pub fn seed_struct_expectation(
    context: &mut Context,
    name: &Global,
    universes: &Universes,
    resolved: &[Term],
    term: &Lowered,
    mode: &Mode,
) -> Result<(), Error> {
    if let Mode::Check(expected) = mode
        && let Subterm::StructType(StructType {
            name: expected_name,
            ..
        }) = Term::unwrap_or_clone(reduce_with(context, &expected.type_)?)
        && expected_name == *name
    {
        let seeded = Term::struct_type_at(*name, universes.clone(), resolved.to_vec());
        expect_as(context, term, &seeded, expected)?;
    }
    Ok(())
}

/// The `..base` spread path of a struct literal: the base is elaborated once and let-bound in a fresh frame, each written override claims the field it names, as a literal's entry does ([`placed_members`]), and every remaining plain field and superclass edge copies from the base by positional projection (a superclass field is *copied*, not re-resolved, and `use _` says so in writing). An `@` field left out is never copied: what it states is stated of the fields the new value has, so it is inferred anew as it is in any literal, and the author who means the base's writes `@label = base.label`.
///
/// The parameters are minted *inside* the frame: an omitted parameter's metavariable may need to solve to a projection of the bound base (e.g. `?A := b.A`), which is only in scope there. The result type is reduced before the frame closes — the `elaborate_let` discipline — so occurrences of the binder unfold to the base before escaping the rebuilt `let b = base; Name { … }`, which downstream stages see as existing nodes.
fn elaborate_struct_spread(
    context: &mut Context,
    struct_decl: &StructDecl,
    universes: &Universes,
    literal: &WrittenStruct,
    base: &Lowered,
    term: &Lowered,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let WrittenStruct {
        name,
        params,
        entries,
        ..
    } = literal;

    // The base must be a value of this very struct: positional projections would happily copy from a structurally-matching tuple or a same-shaped foreign struct otherwise. Its *parameters* may differ from the literal's — the parameter-changing update — since every copied field is checked against the new instantiated field type anyway.
    let (base, base_type) = elaborate(context, base, Mode::Infer)?;
    let base_type = reduce_with(context, &base_type)?;
    if !matches!(
        &*base_type,
        Subterm::StructType(StructType { name: base_name, .. }) if base_name == name
    ) {
        return Err(Error::spread_base_type_mismatch(*name, base_type.clone()));
    }

    let label = context.fresh(None);

    let (rebuilt, result_type) = context.with_frame(|context| {
        context.define_assuming(&label, &base_type, &base);

        let resolved = resolve_struct_params(context, name, struct_decl, params, term)?;
        seed_struct_expectation(context, name, universes, &resolved, term, mode)?;

        let field_telescope = struct_decl.fields_at(&resolved);

        // The hidden slots are the telescope's `@` and `use` fields; what an edge reaches is unused here, because a spread *copies* a superclass field from the base rather than re-resolving it.
        let slots = field_telescope.marks();
        let labels = field_telescope.labels();
        let overrides = filled_fields(context, name, &field_telescope, entries)?;

        // One source per declared position: the override where written; elsewhere a plain field and an edge are the bound base's, by positional projection, and an `@` field is inferred anew.
        let copies: Vec<Lowered> = (0..overrides.len())
            .map(|position| Lowered::proj_struct(Lowered::free_var(&label), *name, position))
            .collect();
        let sources: Vec<FieldSource> = overrides
            .iter()
            .enumerate()
            .map(|(position, override_)| match override_ {
                Some(field) => FieldSource::Written(
                    field,
                    Some(field_site(*name, labels[position], &slots, position)),
                ),
                None if slots[position] == Plicity::Implicit => {
                    inferred_field(name, &labels, &slots, position)
                }
                None => FieldSource::Written(&copies[position], None),
            })
            .collect();
        let mut elaborated = Vec::with_capacity(sources.len());
        check_dependent_fields(context, field_telescope, &sources, term, &mut elaborated)?;

        // Reduce inside the frame, where the binder is defined: occurrences of it in the result type unfold to the base before escaping the `let`.
        let result_type = reduce_with(
            context,
            &Term::struct_type_at(*name, universes.clone(), resolved.clone()),
        )?;

        Ok::<_, Error>((
            Term::struct_at(*name, universes.clone(), resolved, elaborated),
            result_type,
        ))
    })?;

    Ok((Term::let_(&label, base_type, base, rebuilt), result_type))
}
