use {
    super::{
        Fill, Misaligned, Misplaced, SlotPositions, align, align_run, check_args_against,
        insert_implicit_argument, is_placeholder,
    },
    crate::{
        Context, Error, Expectation, FieldReading, Mode, Occurrence, RecordKeyword,
        attempt_witness_goal, check, check_as, elaborate, expect_as, is_prop, reduce_with,
        resolve_witness_goal,
    },
    curios_common::{Plicity, Symbol},
    curios_core::{
        ArgumentSite, CalleeId, Entry, Extent, Global, Mention, Probe, Struct, StructDecl,
        StructEntry, StructType, Subterm, Telescope, Term, UniverseContext, Universes,
        WitnessOrigin, WitnessRole, instantiate_universes,
    },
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
    let arguments = universes.clone();
    let result_sort =
        instantiate_universes(&struct_decl.result_sort, &arguments).map_err(Error::from)?;
    Ok((
        StructDecl {
            universe_context: UniverseContext::empty(),
            arity,
            result_sort,
            module: struct_decl.module,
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
    st: &StructType,
    term: &Term,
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
            None => Error::unknown_declaration(*name),
        });
    };
    let (parameters, result_sort, universes) = if universes.is_empty() {
        let occurrence = Occurrence {
            instantiated: *name,
            extent: term.extent(),
        };
        let (parameters, universes) =
            context.instantiate_universe_bound(&universe_context, &written, occurrence)?;
        let result_sort = instantiate_universes(&written_sort, &universes).map_err(Error::from)?;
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
            result_sort,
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
        result_sort,
    ))
}

/// Where one field position's value comes from: a written term to check, or — for a hidden field with no written fill — what a call's omitted argument of that mark is filled with, at the position's instantiated type: a witness goal for a concept's `use`-marked field, an inferred value or a discharged bound for an `@` field.
pub enum FieldSource<'a> {
    /// A written term, beside the slot of the structure it fills, where it fills one: a record literal's field does, a tuple's component is of the tuple type's own making.
    Written(&'a Term, Option<ArgumentSite>),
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
    origin: &Term,
    elaborated: &mut Vec<Term>,
) -> Result<(), Error> {
    curios_tracing::profile!("struct::check_dependent_fields");
    // One walk, each field type opened once at every field before it: reopening the rest after each field would rewrite every later type, whose metavariable spines name every earlier field, and make a long literal cubic.
    let (fields, ()) = tele.walk_producing(|index, _, ty| match &sources[index] {
        FieldSource::Written(field, site) => check_as(
            context,
            field,
            Expectation {
                type_: ty,
                site: site.clone(),
            },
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

/// Type a struct literal against its registry entry. The struct's `name` makes it self-describing, so this synthesizes (like `elaborate_variant`, not the purely-checked `elaborate_tuple`): the parameters come from the written head — a bare-name head mints one fresh metavariable per parameter, solved by the field checks (and, in `Check` mode, the `expect` turnaround unifying the result `StructType` against the expected type) — and the fields are checked in declaration order through the (dependent) field telescope.
pub fn elaborate_struct(
    context: &mut Context,
    s: &Struct,
    term: &Term,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let elaborated = elaborate_struct_entries(context, s, term, mode)?;
    // What each labelled entry names, once every entry has met its field.
    for entry in &s.entries {
        if let StructEntry::Field(Some(label)) | StructEntry::Implicit(Some(label)) = entry {
            context.resolved_label(label, s.name);
        }
    }

    Ok(elaborated)
}

/// [`elaborate_struct`]'s literal, its entries met with the fields they fill.
fn elaborate_struct_entries(
    context: &mut Context,
    s: &Struct,
    term: &Term,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let Struct {
        name,
        universes: written_universes,
        params,
        fields,
        entries,
    } = s;

    let Some(struct_decl) = context.struct_decl(name).cloned() else {
        return Err(match context.declared_type(name) {
            Some(found) => Error::not_a_struct_type(found.clone()),
            None => Error::unknown_declaration(*name),
        });
    };
    let explicit_universes = (!written_universes.is_empty()).then_some(written_universes);
    let occurrence = Occurrence {
        instantiated: *name,
        extent: term.extent(),
    };
    let (struct_decl, universes) =
        instantiate_struct_decl(context, struct_decl, explicit_universes, occurrence)?;

    // Construction privacy: a private-representation struct may be built only within its declaring module's subtree. Checked here (alongside projection privacy in `elaborate_proj`) via `island`, set per item by `elaborate_definitions_suffix`.
    if !struct_decl.rep_public
        && context
            .island()
            .is_some_and(|island| !island.is_within(&struct_decl.module))
    {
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

    // A `..base` spread takes its own path: the base is let-bound in a fresh frame and every unwritten position copies from it.
    let members = match Literal::of(name, entries)? {
        Literal::Whole(members) => members,
        Literal::Spread(overrides) => {
            return elaborate_struct_spread(
                context,
                &struct_decl,
                &universes,
                s,
                &overrides,
                term,
                mode,
            );
        }
    };

    let resolved = resolve_struct_params(context, name, &struct_decl, params, term)?;
    seed_struct_expectation(context, name, &universes, &resolved, term, mode)?;

    // Instantiate the field telescope at the resolved parameters.
    let field_telescope = struct_decl.fields_at(&resolved);

    // A structure's `@` fields and a concept's `use`-marked (superclass) fields are the hidden slots of the field telescope, and the entries meet them as a call's arguments meet a function's ([`align`]): the plain entries are the plain fields, in order, and before each the hidden entries written are the first of the hidden fields that precede it, in order. A hidden field left out, or written `@_` or `use _`, is filled as a call's omitted argument of its mark is: an edge by witness resolution, an `@` field by inference. The check order is telescope order.
    let slots = field_telescope.marks();
    // The concept each `use` position edges to is kept beside it rather than dropped: an unfilled position becomes a resolution goal, and that goal's provenance is the one place the superclass can be named as itself.
    let use_positions: Vec<(usize, Global)> = match context.concept(name) {
        Some(concept) => concept.edges(&field_telescope),
        None => Vec::new(),
    };

    // The written entries in order, each under its mark. A value with fields and no entries is the normal form — what this function rebuilds, and what the compiler builds whole: every slot in order, so each field stands under its slot's mark and the value reads as the literal written in full. One with neither is the literal written with no entries, every hidden slot left out.
    let written: Vec<(Plicity, Option<&str>, &Term)> = match entries.is_empty() {
        true if fields.is_empty() => Vec::new(),
        true if fields.len() == slots.len() => fields
            .iter()
            .zip(&slots)
            .map(|(field, mark)| (*mark, None, field))
            .collect(),
        true => {
            return Err(Error::wrong_number_of_fields(
                *name,
                record_keyword(context, name),
                slots.len(),
                fields.len(),
                Vec::new(),
                Vec::new(),
                Vec::new(),
            ));
        }
        false => members
            .iter()
            .zip(fields)
            .map(|(member, field)| (member.mark(), member.label(), field))
            .collect(),
    };
    if written.iter().any(|(mark, ..)| *mark == Plicity::Witness) && context.concept(name).is_none()
    {
        return Err(Error::use_entry_outside_concept(*name));
    }

    let labels = field_telescope.labels();
    let members = written
        .iter()
        .map(|(mark, label, field)| (*mark, *label, field.extent()))
        .collect::<Vec<_>>();
    let fills = aligned_fields(
        name,
        record_keyword(context, name),
        &field_telescope,
        &members,
    )?;
    let sources = fills
        .iter()
        .zip(&slots)
        .enumerate()
        .map(|(position, (fill, slot))| {
            // A hidden field written `@_` or `use _` holds its place and says nothing, so it is filled as one left out is.
            let fill =
                fill.unless_placeholder(*slot, |member| is_placeholder(context, written[member].2));
            match fill {
                Fill::Written(member) => FieldSource::Written(
                    written[member].2,
                    Some(field_site(*name, labels[position], &slots, position)),
                ),
                Fill::Implicit => FieldSource::Infer {
                    func: CalleeId::Structure(*name),
                    label: labels[position].to_string(),
                    position: slots[..position]
                        .iter()
                        .filter(|earlier| **earlier == Plicity::Implicit)
                        .count(),
                },
                // A `use` position is an anonymous superclass field, so the provenance names the concept it *edges to* rather than reaching for a label, which it does not have; the report spells it where its reader stands.
                Fill::Witness => FieldSource::Resolve {
                    func: CalleeId::Function(Mention::Declaration(*name)),
                    edge: use_positions
                        .iter()
                        .find(|(index, _)| *index == position)
                        .map(|(_, edge)| *edge),
                },
            }
        })
        .collect::<Vec<_>>();

    let mut elaborated = Vec::with_capacity(sources.len());
    check_dependent_fields(context, field_telescope, &sources, term, &mut elaborated)?;

    Ok((
        Term::struct_at(*name, universes.clone(), resolved.clone(), elaborated),
        Term::struct_type_at(*name, universes, resolved),
    ))
}

/// An entry of a struct literal that is no spread, under the label it was written with: a plain field, an `@` field, or a `use` entry, which writes none.
#[derive(Clone, Copy)]
enum Member<'a> {
    Field(Option<&'a str>),
    Implicit(Option<&'a str>),
    Use,
}

impl<'a> Member<'a> {
    /// The mark the member is written under.
    fn mark(self) -> Plicity {
        match self {
            Member::Field(_) => Plicity::Explicit,
            Member::Implicit(_) => Plicity::Implicit,
            Member::Use => Plicity::Witness,
        }
    }

    /// The label the member was written with.
    fn label(self) -> Option<&'a str> {
        match self {
            Member::Field(label) | Member::Implicit(label) => label,
            Member::Use => None,
        }
    }
}

/// What a struct literal's entries write, its spread told from its members once: a member an entry, or a spread ahead of the members written over it. A spread stands first and alone, so each path reads members and meets no spread among them.
enum Literal<'a> {
    Whole(Vec<Member<'a>>),
    Spread(Vec<Member<'a>>),
}

impl<'a> Literal<'a> {
    /// The literal `entries` write, of the structure `name`: refused where a spread is not the first entry, or is one of several.
    fn of(name: &Global, entries: &'a [StructEntry]) -> Result<Self, Error> {
        let members = |entries: &'a [StructEntry]| {
            entries
                .iter()
                .map(|entry| match entry {
                    StructEntry::Field(label) => Some(Member::Field(label.as_deref())),
                    StructEntry::Implicit(label) => Some(Member::Implicit(label.as_deref())),
                    StructEntry::Use => Some(Member::Use),
                    StructEntry::Spread => None,
                })
                .collect::<Option<Vec<_>>>()
        };
        let spreads = entries
            .iter()
            .filter(|entry| matches!(entry, StructEntry::Spread))
            .count();

        match (entries.split_first(), spreads) {
            (Some((StructEntry::Spread, overrides)), _) => members(overrides)
                .map(Literal::Spread)
                .ok_or_else(|| Error::multiple_spreads(*name)),
            (_, 0 | 1) => members(entries)
                .map(Literal::Whole)
                .ok_or_else(|| Error::spread_not_first(*name)),
            _ => Err(Error::multiple_spreads(*name)),
        }
    }
}

/// One member written where a structure's or a concept's fields are met: its mark, the label it is written with, and where it was written.
pub type WrittenMember<'w> = (Plicity, Option<&'w str>, Option<Extent>);

/// How each of the fields `fields` holds is filled, the fields of `name`, by one of the `written` members or, a hidden one, left out: what a literal's entries and a structure pattern's fields are both read by. Every member meets its field by one walk, as a call's arguments meet its parameters ([`align()`]), and the walk's first refusal in the order written is the one reported: the plain members are the plain fields in order, a wrong count of them reported with the labels it can name, and the hidden ones meet the hidden fields of their run. A plain member is held to its field's label by position, a plain member labelled as a hidden field is that field unmarked, and a hidden one is held to the label it is written with: it says which field the author meant and selects nothing. In a dependent telescope the written order is the check order, so no member is reordered.
pub fn aligned_fields(
    name: &Global,
    keyword: RecordKeyword,
    fields: &Telescope<()>,
    written: &[WrittenMember],
) -> Result<Vec<Fill>, Error> {
    let slots = fields.marks();
    let labels = fields.labels();
    let plain = written
        .iter()
        .filter(|(mark, ..)| *mark == Plicity::Explicit)
        .map(|(_, label, _)| *label)
        .collect::<Vec<_>>();
    // Superclass fields are anonymous, so no written label can target one: a labeled entry naming a superclass is just an unknown field, caught by the positional validation below.
    let plain_labels: Vec<&str> = labels
        .iter()
        .enumerate()
        .filter(|(position, _)| slots[*position] == Plicity::Explicit)
        .map(|(_, label)| *label)
        .collect();

    // Each labelled member is read against the fields before any is counted, so a field written under the other mark, twice or after a field declared after it is refused as what it is, where a count would say only how many were written.
    let mut reached: Option<usize> = None;
    for (index, (mark, label, at)) in written.iter().enumerate() {
        let Some(label) = label else { continue };
        if let Some(mismarked) = mismarked(name, &labels, &slots, *mark, label) {
            return Err(mismarked.at_opt(*at));
        }
        let Some(slot) =
            (0..slots.len()).find(|slot| slots[*slot] == *mark && labels[*slot] == *label)
        else {
            continue;
        };
        if reached.is_some_and(|reached| slot <= reached) {
            let repeated = written[..index]
                .iter()
                .any(|(earlier, written, _)| earlier == mark && *written == Some(*label));
            return Err(Error::field_out_of_order(
                *name,
                keyword,
                spelled(*mark, label),
                written_fields(&labels, &slots),
                FieldReading::Literal,
                repeated,
            )
            .at_opt(*at));
        }
        reached = Some(slot);
    }

    // What a wrong count of plain members reports, made where the alignment answers a plain field with no member or a plain member with no field.
    let miscounted = || {
        // Where every written member carries its label, the labels say which fields are absent and which are no field of the struct; a positional one says only how many it wrote, so what it lacks is the declared tail.
        let named = |labels: Vec<&str>| {
            labels
                .into_iter()
                .filter(|label| !label.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>()
        };
        let (missing, surplus) = match plain.iter().copied().collect::<Option<Vec<_>>>() {
            Some(written) => (
                named(
                    plain_labels
                        .iter()
                        .copied()
                        .filter(|label| !written.contains(label))
                        .collect(),
                ),
                named(
                    written
                        .iter()
                        .copied()
                        .filter(|label| !plain_labels.contains(label))
                        .collect(),
                ),
            ),
            None => (
                named(plain_labels.iter().copied().skip(plain.len()).collect()),
                Vec::new(),
            ),
        };

        // A plain member past the plain fields may be meant for a hidden one, so a structure's `@` fields are named with the count; a concept's hidden fields are superclass edges, written `use`, and none is named.
        let hidden = match plain.len() > plain_labels.len() {
            true => labels
                .iter()
                .zip(&slots)
                .filter(|(_, mark)| **mark == Plicity::Implicit)
                .map(|(label, _)| label.to_string())
                .collect(),
            false => Vec::new(),
        };

        Error::wrong_number_of_fields(
            *name,
            keyword,
            plain_labels.len(),
            plain.len(),
            missing,
            surplus,
            hidden,
        )
    };

    // One member per declared position, by the alignment walk, whose first refusal in the order written is the one reported: a plain field with no member or a plain member with no field, as the count with the labels it can name; a hidden member of the other mark than the field it meets; or one with no hidden field left in its run — written after the plain field the run precedes, or past the last of it.
    let marks = written.iter().map(|(mark, ..)| *mark).collect::<Vec<_>>();
    let fills = align(&slots, &marks).map_err(|misaligned| match misaligned {
        Misaligned::Surplus { member } => {
            Error::hidden_member_without_slot(marks[member]).at_opt(written[member].2)
        }
        Misaligned::Mark { member, slot } => {
            Error::hidden_member_out_of_order(marks[member], slots[slot], fields.hints()[slot])
                .at_opt(written[member].2)
        }
        Misaligned::Missing | Misaligned::Extra { .. } => miscounted(),
    })?;

    // A plain member's label is held to the field it fills, once the walk has placed every one.
    for (position, written) in plain.iter().enumerate() {
        let Some(written) = written else { continue };
        let declared = plain_labels.get(position).copied().unwrap_or_default();
        if declared != *written {
            return Err(Error::unknown_struct_field(
                *name,
                keyword,
                (*written).to_string(),
                plain_labels
                    .iter()
                    .filter(|l| !l.is_empty())
                    .map(|l| l.to_string())
                    .collect(),
            ));
        }
    }

    for (position, fill) in fills.iter().enumerate() {
        let Some((mark, Some(label), at)) = fill.member().map(|member| written[member]) else {
            continue;
        };
        if mark != Plicity::Explicit && labels[position] != label {
            return Err(Error::unknown_struct_field(
                *name,
                keyword,
                format!("@{label}"),
                written_fields(&labels, &slots),
            )
            .at_opt(at));
        }
    }

    Ok(fills)
}

/// The slot of the fields `fields` holds, the fields of `name`, each of a struct pattern's `written` members reads, in the order they are written: the literal's rule ([`aligned_fields`]), where a field may be left out, since a pattern reads a value a literal builds whole. A positional plain member reads the next plain field, a labelled one the field its label names, held to that field's mark, and a hidden one written alone the next hidden field of its run, ahead of the plain field the run precedes. Each reads past the one before it, so the written order is the declared order.
pub fn read_fields(
    name: &Global,
    keyword: RecordKeyword,
    fields: &Telescope<()>,
    written: &[WrittenMember],
) -> Result<Vec<usize>, Error> {
    let slots = fields.marks();
    let labels = fields.labels();
    let plain_labels = || {
        labels
            .iter()
            .zip(&slots)
            .filter(|(label, mark)| **mark == Plicity::Explicit && !label.is_empty())
            .map(|(label, _)| label.to_string())
            .collect::<Vec<_>>()
    };
    let mut next = 0;
    let mut read = Vec::with_capacity(written.len());
    for (mark, label, at) in written {
        let slot = match label {
            Some(label) => {
                if let Some(mismarked) = mismarked(name, &labels, &slots, *mark, label) {
                    return Err(mismarked.at_opt(*at));
                }
                let named = |slot: &usize| slots[*slot] == *mark && labels[*slot] == *label;
                let spelled = spelled(*mark, label);
                match (next..slots.len()).find(named) {
                    Some(slot) => slot,
                    None if (0..next).any(|slot| named(&slot)) => {
                        let repeated = read.iter().any(named);
                        return Err(Error::field_out_of_order(
                            *name,
                            keyword,
                            spelled,
                            written_fields(&labels, &slots),
                            FieldReading::Pattern,
                            repeated,
                        )
                        .at_opt(*at));
                    }
                    None => {
                        let available = match mark {
                            Plicity::Explicit => plain_labels(),
                            _ => written_fields(&labels, &slots),
                        };
                        return Err(Error::unknown_struct_field(
                            *name, keyword, spelled, available,
                        )
                        .at_opt(*at));
                    }
                }
            }
            None if *mark == Plicity::Explicit => {
                match (next..slots.len()).find(|slot| slots[*slot] == Plicity::Explicit) {
                    Some(slot) => slot,
                    None => {
                        let count = |marks: &mut dyn Iterator<Item = Plicity>| {
                            marks.filter(|mark| *mark == Plicity::Explicit).count()
                        };
                        let hidden = labels
                            .iter()
                            .zip(&slots)
                            .filter(|(_, mark)| **mark == Plicity::Implicit)
                            .map(|(label, _)| label.to_string())
                            .collect();
                        return Err(Error::wrong_number_of_fields(
                            *name,
                            keyword,
                            count(&mut slots.iter().copied()),
                            count(&mut written.iter().map(|(mark, ..)| *mark)),
                            Vec::new(),
                            Vec::new(),
                            hidden,
                        )
                        .at_opt(*at));
                    }
                }
            }
            None => match slots.get(next) {
                Some(slot) if slot == mark => next,
                Some(Plicity::Explicit) | None => {
                    return Err(Error::hidden_member_without_slot(*mark).at_opt(*at));
                }
                Some(slot) => {
                    return Err(Error::hidden_member_out_of_order(
                        *mark,
                        *slot,
                        fields.hints()[next],
                    )
                    .at_opt(*at));
                }
            },
        };
        read.push(slot);
        next = slot + 1;
    }

    Ok(read)
}

/// The refusal of a plain entry `written` labels, where the label is a hidden field's of `name`: a hidden field is written under its mark wherever it is written, so one written as a plain field is that, and no unknown field.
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

/// The labelled fields in order as a literal writes them, a hidden one under its mark: what a refusal of a misnamed hidden entry lists.
fn written_fields(labels: &[&str], slots: &[Plicity]) -> Vec<String> {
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
    params: &[Term],
    term: &Term,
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
    term: &Term,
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

/// The `..base` spread path of a struct literal: the base is elaborated once and let-bound in a fresh frame, written overrides claim their declared positions by label — an order-preserving subsequence of the field telescope, so written order stays check order — a hidden entry claims the next hidden field after the entries before it, and every remaining plain field and superclass edge copies from the base by positional projection (a superclass field is *copied*, not re-resolved, and `use _` says so in writing). An `@` field left out is never copied: what it states is stated of the fields the new value has, so it is inferred anew as it is in any literal, and the author who means the base's writes `@label = base.label`.
///
/// The parameters are minted *inside* the frame: an omitted parameter's metavariable may need to solve to a projection of the bound base (e.g. `?A := b.A`), which is only in scope there. The result type is reduced before the frame closes — the `elaborate_let` discipline — so occurrences of the binder unfold to the base before escaping the rebuilt `let b = base; Name { … }`, which downstream stages see as existing nodes.
fn elaborate_struct_spread(
    context: &mut Context,
    struct_decl: &StructDecl,
    universes: &Universes,
    s: &Struct,
    members: &[Member],
    term: &Term,
    mode: &Mode,
) -> Result<(Term, Term), Error> {
    let Struct {
        name,
        params,
        fields,
        ..
    } = s;

    // The base must be a value of this very struct: positional projections would happily copy from a structurally-matching tuple or a same-shaped foreign struct otherwise. Its *parameters* may differ from the literal's — the parameter-changing update — since every copied field is checked against the new instantiated field type anyway.
    let (base, base_type) = elaborate(context, &fields[0], Mode::Infer)?;
    let base_type = reduce_with(context, &base_type)?;
    if !matches!(
        &*base_type,
        Subterm::StructType(StructType { name: base_name, .. }) if base_name == name
    ) {
        return Err(Error::spread_base_type_mismatch(*name, base_type.clone()));
    }

    let label = context.fresh(None);

    let (rebuilt, result_type) = context.with_frame(|context| {
        context.define_assuming(&label, &base_type, &base, None);

        let resolved = resolve_struct_params(context, name, struct_decl, params, term)?;
        seed_struct_expectation(context, name, universes, &resolved, term, mode)?;

        let field_telescope = struct_decl.fields_at(&resolved);

        // The hidden slots are the telescope's `@` and `use` fields; what an edge reaches is unused here, because a spread *copies* a superclass field from the base rather than re-resolving it.
        let slots = field_telescope.marks();

        if members.iter().any(|member| matches!(member, Member::Use))
            && context.concept(name).is_none()
        {
            return Err(Error::use_entry_outside_concept(*name));
        }

        let labels = field_telescope.labels();
        let is_hidden = |position: usize| slots[position] != Plicity::Explicit;
        let listed = || {
            labels
                .iter()
                .enumerate()
                .filter(|(position, label)| !is_hidden(*position) && !label.is_empty())
                .map(|(_, label)| label.to_string())
                .collect::<Vec<_>>()
        };

        // The entries after the spread, in written order. A labeled override names its field, and the overrides are an order-preserving subsequence of the fields: positional values would be ambiguous across the spread's gaps, so every plain override is labeled.
        //
        // The hidden entries meet the hidden fields as hidden members meet their slots anywhere, a run at a time ([`align_run`]): those written before an override meet the hidden fields between the override before it and its own, and those after the last meet the rest, a plain field left to the base standing in no run's way. One walk in the order written places both, so the first entry that is wrong is the one refused.
        let place_run = |span: std::ops::Range<usize>,
                         run: &[(usize, Plicity)],
                         placed: &mut Vec<(usize, usize)>| {
            let positions = span
                .filter(|position| is_hidden(*position))
                .collect::<Vec<_>>();
            let run_slots = positions
                .iter()
                .map(|position| slots[*position])
                .collect::<Vec<_>>();
            let written = run.iter().map(|(_, mark)| *mark).collect::<Vec<_>>();
            let fills = align_run(&run_slots, &written).map_err(|misplaced| match misplaced {
                Misplaced::Surplus { member } => Error::hidden_member_without_slot(written[member])
                    .at_opt(fields[1 + run[member].0].extent()),
                Misplaced::Mark { member, slot } => Error::hidden_member_out_of_order(
                    written[member],
                    run_slots[slot],
                    field_telescope.hints()[positions[slot]],
                )
                .at_opt(fields[1 + run[member].0].extent()),
            })?;
            placed.extend(
                positions
                    .iter()
                    .zip(fills)
                    .filter_map(|(position, fill)| fill.map(|member| (*position, run[member].0))),
            );

            Ok::<_, Error>(())
        };
        // Each field an entry fills, beside the entry, in the fields' order; the first field the next override may name; and the hidden entries written since the last override.
        let mut placed: Vec<(usize, usize)> = Vec::new();
        let mut from = 0;
        let mut run: Vec<(usize, Plicity)> = Vec::new();
        for (member, written) in members.iter().enumerate() {
            match *written {
                Member::Field(Some(written)) => {
                    let named =
                        |position: &usize| !is_hidden(*position) && labels[*position] == written;
                    match (from..labels.len()).find(named) {
                        Some(position) => {
                            place_run(from..position, &run, &mut placed)?;
                            run.clear();
                            placed.push((position, member));
                            from = position + 1;
                        }
                        // Found only among the fields already passed: repeated, or out of order.
                        None if (0..from).any(|position| named(&position)) => {
                            return Err(Error::spread_override_out_of_order(
                                *name,
                                written.to_string(),
                                listed(),
                            ));
                        }
                        None => {
                            if let Some(unmarked) =
                                mismarked(name, &labels, &slots, Plicity::Explicit, written)
                            {
                                return Err(unmarked);
                            }
                            return Err(Error::unknown_struct_field(
                                *name,
                                record_keyword(context, name),
                                written.to_string(),
                                listed(),
                            ));
                        }
                    }
                }
                Member::Field(None) => {
                    return Err(Error::unlabeled_spread_override(*name));
                }
                Member::Implicit(_) | Member::Use => run.push((member, written.mark())),
            }
        }
        place_run(from..labels.len(), &run, &mut placed)?;

        let mut overrides: Vec<Option<&Term>> = vec![None; field_telescope.len()];
        for (position, member) in placed {
            let field = &fields[1 + member];
            // A hidden entry's written name is held to the field it fills, as in a literal with no spread.
            if let Member::Implicit(Some(written)) = members[member]
                && labels[position] != written
            {
                return Err(Error::unknown_struct_field(
                    *name,
                    record_keyword(context, name),
                    format!("@{written}"),
                    written_fields(&labels, &slots),
                )
                .at_opt(field.extent()));
            }
            // A hidden field written `@_` or `use _` is claimed and left as the spread leaves it.
            if slots[position] == Plicity::Explicit || !is_placeholder(context, field) {
                overrides[position] = Some(field);
            }
        }

        // One source per declared position: the override where written; elsewhere a plain field and an edge are the bound base's, by positional projection, and an `@` field is inferred anew.
        let copies: Vec<Term> = (0..overrides.len())
            .map(|position| Term::proj_struct(Term::free_var(&label), *name, position))
            .collect();
        let sources: Vec<FieldSource> = overrides
            .iter()
            .enumerate()
            .map(|(position, override_)| match override_ {
                Some(field) => FieldSource::Written(
                    field,
                    Some(field_site(*name, labels[position], &slots, position)),
                ),
                None if slots[position] == Plicity::Implicit => FieldSource::Infer {
                    func: CalleeId::Structure(*name),
                    label: labels[position].to_string(),
                    position: slots[..position]
                        .iter()
                        .filter(|earlier| **earlier == Plicity::Implicit)
                        .count(),
                },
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
