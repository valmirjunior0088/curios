mod demand;
use demand::*;
pub use demand::{Ahead, DEMAND_OVERTAKEN, DEMAND_TAKEN, DEMAND_VOID, Helping};

mod own_method;
use own_method::*;

mod recovery;
use recovery::*;

mod recursions;
use recursions::*;

#[cfg(test)]
mod tests;

use {
    super::{
        Expectation, Mode, check_args_against, elaborate, elaborate_func_type_sized, refused_entry,
    },
    crate::{
        Answered, Context, Declared, ErasedSite, Error, Established, GoalReport, GoalSite,
        Published, Readers, RecordKeyword, Settling, Traces, Vectors, Zonked, body_is_unfolded_to,
        body_levels, check, check_concept_registry, check_is_sort, check_proof_totality,
        check_type_totality, classify_totality, compared_levels, decide_polarities,
        definition_variances, field_variances, finalize_definition, finalize_signature,
        goals_written, group_levels, hold_prop, hold_variances, member_variances, parameter_field,
        premise_answering, record_definition_totalities, record_superclasses, record_variances,
        reduce_with, register_witness, report_goals, result_sort_only_metas, sort_family_levels,
        state_proof_binders, stuck_on_goal, superclass_targets, test_program_tail,
        validate_entry_universes, validate_universes, zonk_arity, zonk_entry, zonk_published,
        zonk_solved_term_metas, zonk_sort,
    },
    curios_analysis::{definition_applications, group_applications, group_totality},
    curios_common::{Candidates, Mount, Plicity, Qualifier, grown, recurse},
    curios_core::{
        Advance, Apply, Argument, Bound, Build, Constructors, Declarations, Definition,
        DefinitionKind, Definitions, Entry, Entrypoint, Foreign, Free, Func, FuncType, Global,
        GroundSort, InductDecl, InductParam, Item, Items, Level, Made, MetavarId, MetavarOrigin,
        Names, Nominal, Nominals, Order, Places, Probe, RecItem, Revised, StructDecl, Subterm,
        Telescope, Term, Totality, UniverseConstraintOrigin, UniverseContext, Universes, Visit,
        stamp_declaration_instance,
    },
    curios_surface::{Lowered, Minted, Node, Transient},
    curios_tracing::{profile, sample},
    std::{collections::BTreeSet, rc::Rc},
};

/// Record what a declaration's domains impose on its result sort, each at the level typing read it at, one level to each domain: the first `uniform_count` are parameters, one rung above the result's level, and the rest must fit under it.
///
/// **Typing's level, not the reduct's**, the level the certifier sizes a domain at, which types it as written: "a former sized as typing read its parts sits where the certifier types it" (`documentation/design/theory/a-universe-level-is-implicit-cumulative-and-settles-by-where-it-stands.md`). Read off a domain's reduct, an occurrence at a level its value drops — `/sys/List/List.{c}(Nat)`, which reduces to a node at `0`, or a type-valued definition's call — leaves the declaration's levels free to put the domain above its family, which the certifier refuses.
fn size_domains(
    context: &mut Context,
    domains: &[(Plicity, Free, Term)],
    levels: &[Level],
    uniform_count: usize,
    result_sort: &GroundSort,
) -> Result<(), Error> {
    let result_level = result_sort.level();

    for (position, ((_, _, domain), level)) in domains.iter().zip(levels).enumerate() {
        let upper = match position < uniform_count {
            true => result_level.checked_add(1).map_err(Error::from)?,
            false => result_level.clone(),
        };
        context
            .universes_mut()
            .add_leq(
                level.clone(),
                upper,
                UniverseConstraintOrigin::Sized {
                    extent: domain.extent(),
                },
            )
            .map_err(Error::from)?;
    }

    Ok(())
}

/// The sort `end`, what a former's type states past its binders, is.
fn landing(end: &Term) -> GroundSort {
    match &**end {
        Subterm::Sort(sort) => GroundSort::of(sort),
        _ => None,
    }
    // A header writes `Type` or `Prop` and nothing else, and its former's type ends in what it writes, so anything else here is a defect of whoever built the type.
    .unwrap_or_else(|| unreachable!("a former's type ends in the sort its declaration writes"))
}

/// A telescope's members as a walk opened them: each under its mark, at the binder minted for it.
type Members = Vec<(Plicity, Free, Term)>;

/// Walk a (params-first) telescope, checking each binder's type against `Type` under the earlier binders (fresh-gensym, assume), and return the rebuilt `(mark, label, type)` entries, the level typing read each at ([`size_domains`]'s), and the telescope's terminal — opened under those binders. Runs in the caller's frame; the same gensym-then-relabel discipline as `elaborate_tuple_type`.
///
/// **Each member is entered under the mark its entry states.** A `use` entry joins the witness scope as well as the ordinary one, so resolution in the *later* entries' types finds it — which is what a function telescope does for a `use` premise, and what a concept's superclass edge needs to be visible to the field types below it ([`Context::enter`]).
fn check_telescope_entries<B: Bound<Lowered>>(
    context: &mut Context,
    telescope: Telescope<B, Lowered>,
) -> Result<(Members, Vec<Level>, B), Error> {
    let mut entries = Vec::new();
    let mut levels = Vec::new();
    let mut cursor = telescope.cursor();
    while let Some(Entry {
        mark, domain: ty, ..
    }) = cursor.entry()
    {
        let (rebuilt, sort) = match check_is_sort(context, &ty) {
            Ok(checked) => checked,
            Err(error) => return Err(refused_entry(context, &ty, cursor, error)),
        };
        let label = cursor.advance_labelled(|label| context.fresh_from(label));
        context.enter(&label, &rebuilt, mark);
        entries.push((mark, label, rebuilt));
        levels.push(sort.level);
    }
    Ok((
        entries,
        levels,
        cursor.body().expect("a cursor past every entry"),
    ))
}

/// A case's signature as [`check_telescope_entries`] walks a telescope, but for its leading entries, which are its family's parameters: each is the family's own, as its `arity` was elaborated and at the level `param_levels` read it at, entered under the mark the case binds it at and opened at the label the lowering wrote it with, so only the payload is checked, and the targets are handed back as written. Checking a parameter again would read it at levels of its own, which the family would then be generalized over.
fn case_telescope_entries(
    context: &mut Context,
    arity: &Telescope<Telescope<()>>,
    param_levels: &[Level],
    signature: &Telescope<Vec<Lowered>, Lowered>,
) -> Result<(Members, Vec<Level>, Vec<Lowered>), Error> {
    let mut entries = Vec::new();
    let mut levels = Vec::new();
    let mut family = arity.cursor();
    let mut cursor = signature.cursor();
    while let Some(Entry {
        mark,
        domain: written,
        ..
    }) = cursor.entry()
    {
        let (type_, level) = match (family.entry(), param_levels.get(entries.len())) {
            (
                Some(Entry {
                    domain: parameter, ..
                }),
                Some(level),
            ) => (parameter, level.clone()),
            _ => {
                let (rebuilt, sort) = check_is_sort(context, &written)?;
                (rebuilt, sort.level)
            }
        };
        let label = cursor.advance_labelled(|label| context.fresh_from(label));
        if family.entry().is_some() {
            family.advance(Term::free_var(&label));
        }
        context.enter(&label, &type_, mark);
        entries.push((mark, label, type_));
        levels.push(level);
    }

    Ok((
        entries,
        levels,
        cursor.body().expect("a cursor past every entry"),
    ))
}

/// A former's type as its entry spells it, elaborated as [`check_is_sort`] elaborates a type, with the level typing read each binder of its first call at handed back beside it, in order: a record's parameters, which its fields are sized against ([`elaborate_record`]), and a family's, which its constructors are ([`elaborate_family`]), or its indices where it takes no parameter. A former that takes nothing is declared at its result sort and hands back none.
///
/// Its function type is walked by the walk every function type is, which reads each domain's sort, and around it this does what [`elaborate`] does around a term, as `elaborate_func_settle` does: the refusal placed at the term, the extent restamped, the settled node recorded. The elaboration cache is not consulted, a former's type being elaborated once.
fn check_former_type(context: &mut Context, type_: &Lowered) -> Result<(Term, Vec<Level>), Error> {
    let Node::Core(Subterm::FuncType(func_type)) = &**type_ else {
        return Ok((check_is_sort(context, type_)?.0, Vec::new()));
    };
    let (rebuilt, sort, levels) =
        elaborate_func_type_sized(context, func_type).map_err(|error| {
            error
                .at_opt(type_.extent())
                .in_scope(context.reader_scope())
        })?;
    let rebuilt = match type_.extent() {
        Some(extent) => rebuilt.with_extent(extent),
        None => rebuilt,
    };
    context.record_checked(&rebuilt, &sort.term());
    Ok((rebuilt, levels))
}

/// A family's entry as it elaborates, the second phase of its item's elaboration ([`elaborate_module_nominal`]). Its arity and its sort are its former's type `type_` as [`check_former_type`] elaborated it, read in step with the telescope `lowered` spells that type from ([`family_arity`]), so the entry and its former are one term and no second set of universe instances is filed beside the first. Each case's signature opens with the family's parameters as that type elaborated them, at the levels `param_levels` typing read them at ([`case_telescope_entries`]), and its targets are checked against the family's index telescope at the case's own parameters.
///
/// A payload names the item's members by their locals ([`Context::within_group`]), so this runs once every member's signature is assumed.
fn elaborate_family(
    context: &mut Context,
    name: &Global,
    lowered: &InductDecl<Lowered>,
    type_: &Term,
    param_levels: &[Level],
) -> Result<InductDecl, Error> {
    let (arity, result_sort) = family_arity(context, type_, lowered);
    let count = lowered.param_count();
    let member = context
        .group_member(name)
        .expect("a family elaborates as a member of its item");

    let cases = lowered
        .constructors()
        .iter()
        .map(|(tag, case)| {
            let signature = lowered.signature(case);
            let labels = signature
                .labels()
                .iter()
                .map(|label| label.to_string())
                .collect::<Vec<_>>();

            let (entries, levels, targets) = context.with_frame(|context| {
                // Under the signature's own marks: a `use` parameter of the family is a witness slot of every constructor, in scope for the payload types after it.
                let (entries, levels, targets) =
                    case_telescope_entries(context, &arity, param_levels, &signature)?;

                // The targets against the family's index telescope, at the constructor's own parameter binders: what the constructed type states of its family.
                let params = entries
                    .iter()
                    .take(count)
                    .map(|(_, binder, _)| Term::free_var(binder))
                    .collect::<Vec<_>>();
                let indices = arity.open(&params.iter().collect::<Vec<_>>());
                if targets.len() != indices.len() {
                    return Err(Error::wrong_number_of_arguments(
                        indices.len(),
                        targets.len(),
                    ));
                }
                let (targets, ()) = check_args_against(context, indices, &targets)?;
                // The constructed type is settled as every type the declaration writes is: the member at those parameters and targets, which is the family's node once the item is whole.
                let constructed = applied(&member, arity.marks(), params, targets.clone());
                context.record_checked(&constructed, &result_sort.clone().term());

                Ok::<_, Error>((entries, levels, targets))
            })?;
            size_domains(context, &entries, &levels, count, &result_sort)?;

            // Each payload entry is rebuilt under the mark it had, elaboration never changing the calling convention, and the payload held under the parameters it was elaborated over.
            let label_refs = labels.iter().map(String::as_str).collect::<Vec<_>>();
            let (params, payload) = entries.split_at(count);
            let params = params
                .iter()
                .map(|(_, binder, _)| binder)
                .collect::<Vec<_>>();
            let payload =
                Telescope::build_marked(payload.to_vec(), targets).relabel(&label_refs[count..]);
            Ok::<_, Error>((tag.clone(), InductParam::over(&params, payload)))
        })
        .collect::<Result<Vec<_>, Error>>()?;
    let constructors =
        Constructors::try_from(cases).expect("an entry's cases are told apart by their tags");

    Ok(InductDecl::new(
        lowered.universe_context().clone(),
        arity,
        constructors,
        result_sort,
        lowered.rep_public(),
    ))
}

/// The member `member` applied as its former is called: at `params` under the marks its arity binds them at, then at `indices`, a call to each that holds any. Its family's node over them once the item is whole and the member is its former.
fn applied(member: &Free, marks: Vec<Plicity>, params: Vec<Term>, indices: Vec<Term>) -> Term {
    let params = marks.into_iter().zip(params).collect::<Vec<_>>();
    let indices = indices
        .into_iter()
        .map(|index| (Plicity::Explicit, index))
        .collect::<Vec<_>>();

    [params, indices]
        .into_iter()
        .filter(|call| !call.is_empty())
        .fold(Term::free_var(member), |head, call| {
            Term::apply_marked(head, call)
        })
}

/// A family's arity and its sort as its former's type `type_` states them: its parameters, then its indices, each group opened in step with the telescope `lowered` spells it in and closed under the labels that telescope keeps, and what the type ends in past both.
fn family_arity(
    context: &mut Context,
    type_: &Term,
    lowered: &InductDecl<Lowered>,
) -> (Telescope<Telescope<()>>, GroundSort) {
    let owned = |labels: Vec<&str>| {
        labels
            .iter()
            .map(|label| label.to_string())
            .collect::<Vec<_>>()
    };
    let param_labels = owned(lowered.arity().labels());
    let (params, rest, indices) =
        opened_in_step(context, type_, lowered.arity(), lowered.param_count());
    let index_labels = owned(indices.labels());
    let (indices, result_sort, ()) =
        opened_in_step(context, &rest, &indices, lowered.index_count());

    let param_refs = param_labels.iter().map(String::as_str).collect::<Vec<_>>();
    let index_refs = index_labels.iter().map(String::as_str).collect::<Vec<_>>();
    let arity = Telescope::build_marked(
        params,
        Telescope::build_marked(indices, ()).relabel(&index_refs),
    )
    .relabel(&param_refs);

    (arity, landing(&result_sort))
}

/// A record's entry as it elaborates, the analogue of [`elaborate_family`] over the field telescope its parameters end in, so the field types `erase` and later construction sites consult are saturated (implicit insertion) and reduce correctly. Its parameters and its sort are its former's type `type_` as [`check_former_type`] elaborated it, opened in step with the telescope `lowered` spells them in and never checked again: elaborating them a second time would file a second set of universe instances beside the ones already in play. Its fields are checked under them, a field's type naming the item's members by their locals ([`Context::within_group`]).
///
/// `parameters` are the levels typing read the record's parameters at, where its former's type was elaborated, one to each.
fn elaborate_record(
    context: &mut Context,
    name: &Global,
    lowered: &StructDecl<Lowered>,
    type_: &Term,
    parameters: &[Level],
) -> Result<StructDecl, Error> {
    let owned = |labels: Vec<&str>| {
        labels
            .iter()
            .map(|label| label.to_string())
            .collect::<Vec<_>>()
    };
    let param_labels = owned(lowered.arity.labels());
    let field_labels = owned(lowered.fields().labels());
    let count = lowered.param_count();

    // Open the parameters, then check the field telescope they terminate in against `Type` under the binders before it.
    let (param_entries, result_sort, field_entries, field_levels, supers) =
        context.with_frame(|context| -> Result<_, Error> {
            // Under their declared marks, so a `use` parameter is in the witness scope of the fields, as it is in the former's own function type, and a concept's superclass edge in that of the fields below it.
            let (params, result_sort, inner) =
                opened_in_step(context, type_, &lowered.arity, count);
            let result_sort = landing(&result_sort);
            for (mark, binder, domain) in &params {
                context.enter(binder, domain, *mark);
            }
            let (fields, field_levels, ()) = check_telescope_entries(context, inner)?;

            // Soundness of a `Prop`-sorted struct: a `Prop` is governed by proof irrelevance, yet projection is an *unguarded* eliminator — it reads a field out of a value the theory believes is interchangeable with any other. That is consistent only when every field is a proof, so that every projection lands in a `Prop`, the side irrelevance governs; it is checked here at declaration time rather than per projection, so `elaborate_proj` needs no guard.
            if result_sort.is_prop() {
                let keyword = match context.concept(name).is_some() {
                    true => RecordKeyword::Concept,
                    false => RecordKeyword::Struct,
                };
                for ((mark, _, ty), label) in fields.iter().zip(&field_labels) {
                    if !hold_prop(context, ty, ty.extent())? {
                        return Err(Error::informative_prop_struct(
                            *name,
                            keyword,
                            *mark,
                            label.clone(),
                            ty.clone(),
                        )
                        .at_opt(ty.extent()));
                    }
                }
            }

            // What each superclass edge of a concept reaches, read while the parameters its type may name are in scope.
            let supers = match context.concept(name).is_some() {
                true => {
                    let mut edges = Vec::new();
                    for (mark, _, ty) in &fields {
                        // An edge that is a goal reaches no concept until it is filled, and a concept that holds one is held for it before anything reads its edges.
                        if *mark == Plicity::Witness && !stuck_on_goal(context, ty)? {
                            edges.push(ty.clone());
                        }
                    }
                    let supers = superclass_targets(context, name, &edges)?;
                    // A dictionary the concept takes is the one its laws are about, so no edge holds another copy of it.
                    let premises = params
                        .iter()
                        .filter(|(mark, ..)| *mark == Plicity::Witness)
                        .map(|(_, binder, domain)| (*binder, domain.clone()))
                        .collect::<Vec<_>>();
                    for edge in &edges {
                        if let Some(premise) = premise_answering(context, &premises, edge)? {
                            return Err(Error::superclass_of_premise(
                                *name,
                                edge.clone(),
                                premise.clone(),
                            )
                            .at_opt(edge.extent()));
                        }
                    }

                    Some(supers)
                }
                false => None,
            };

            Ok((params, result_sort, fields, field_levels, supers))
        })?;

    assert_eq!(
        parameters.len(),
        param_entries.len(),
        "a struct's former's type is a function type over its parameters, one domain to each"
    );
    let domains = param_entries
        .iter()
        .chain(&field_entries)
        .cloned()
        .collect::<Vec<_>>();
    let levels = parameters
        .iter()
        .chain(&field_levels)
        .cloned()
        .collect::<Vec<_>>();
    size_domains(context, &domains, &levels, count, &result_sort)?;

    let param_refs = param_labels.iter().map(String::as_str).collect::<Vec<_>>();
    let field_refs = field_labels.iter().map(String::as_str).collect::<Vec<_>>();
    let arity = Telescope::build_marked(
        param_entries,
        Telescope::build_marked(field_entries, ()).relabel(&field_refs),
    )
    .relabel(&param_refs);
    if let Some(supers) = supers {
        record_superclasses(context, name, supers)?;
    }

    Ok(StructDecl {
        universe_context: lowered.universe_context.clone(),
        arity,
        result_sort,
        rep_public: lowered.rep_public,
        polarities: lowered.polarities.clone(),
        variances: lowered.variances.clone(),
    })
}

/// The first `count` binders of `type_`'s first call, opened in step with `lowered`'s first `count` entries at one fresh binder each, under the mark and the domain the elaborated type states and the label the lowered telescope keeps, so a read of one answers the binder the declaration wrote; with what `type_` returns past them and what `lowered` ends in past them, both opened at those binders. `type_` itself, where `count` is none.
fn opened_in_step<B: Bound<Lowered>>(
    context: &mut Context,
    type_: &Term,
    lowered: &Telescope<B, Lowered>,
    count: usize,
) -> (Members, Term, B) {
    let mut cursor = lowered.cursor();
    if count == 0 {
        let body = cursor
            .body()
            .expect("a telescope of no entry is its terminal");
        return (Vec::new(), type_.clone(), body);
    }
    // A former's type takes each nonempty group of its entry's telescope in one call, both being spelled from one telescope (`curios_core::former_spelling`).
    let Subterm::FuncType(FuncType { telescope, .. }) = &**type_ else {
        unreachable!("a former's type takes a nonempty group of its entry's telescope in one call");
    };
    let mut written = telescope.cursor();
    let mut binders = Vec::with_capacity(count);
    for _ in 0..count {
        let (Some(Entry { mark, domain, .. }), true) = (written.entry(), cursor.entry().is_some())
        else {
            unreachable!("a former's type and its entry are spelled from one telescope");
        };
        // One binder opens both sides, so a later domain, an index and a field telescope below refer to the same one.
        let binder = cursor.advance_labelled(|label| context.fresh_from(label));
        written.advance(Term::free_var(&binder));
        binders.push((mark, binder, domain));
    }

    (
        binders,
        written
            .body()
            .expect("a former's call holds its group and no more"),
        cursor
            .body()
            .expect("an entry's group holds as many binders as its former's call"),
    )
}

/// A definition's type as `checked`, where a witness's is refused for what its head is: an annotation whose application is refused as applying no function, at a head that names no concept, witnesses nothing — which is what its author is told, at the annotation. A concept that takes no parameter, applied, keeps the refusal its application meets.
fn witness_head_checked<T>(
    context: &mut Context,
    def: &Definition<Lowered>,
    checked: Result<T, Error>,
) -> Result<T, Error> {
    let error = match checked {
        Ok(checked) => return Ok(checked),
        Err(error) => error,
    };
    let concept = written_head(&def.type_).is_some_and(|head| context.concept(&head).is_some());
    if concept || !context.is_witness_declaration(&def.name) {
        return Err(error);
    }
    // What the application was refused as is read off its report, built here where the refusal stands.
    let error = error.shown(context);
    match error.raised() {
        Error::NotAFunction { .. } => {
            Err(Error::witness_head_not_a_concept(def.type_.clone()).at_opt(def.type_.extent()))
        }
        _ => Err(error),
    }
}

/// The global a witness's annotation applies past its premises, where it applies one: the name its author wrote where the concept stands, as the lowering left it for elaboration, a reference, or a former that takes nothing. An intrinsic type's former, as `Nat(Nat)` applies, is none.
fn written_head(type_: &Lowered) -> Option<Global> {
    let mut term = type_;
    while let Node::Core(Subterm::FuncType(func_type)) = &**term {
        term = func_type.telescope.terminal();
    }
    let Node::Core(Subterm::Apply(apply)) = &**term else {
        return None;
    };
    match &*apply.head {
        Node::Transient(Transient::Name(name)) => Some(*name),
        Node::Core(Subterm::Instance(instance)) => Some(instance.name),
        Node::Core(Subterm::StructType(record)) => Some(record.name),
        Node::Core(Subterm::InductType(family)) => Some(family.name),
        _ => None,
    }
}

/// Type-check a single non-recursive top-level definition, define it among the declarations, and return its rebuilt form. The flat analogue of `elaborate_let`'s per-binding work, minus the `with_frame`/tail recursion: the binding must stay in scope for every later item and the entrypoint body. The *rebuilt* body is `define`d (implicit insertion makes the lowered one no longer interchangeable; see the comment below), and the rebuilt `Definition` flows on to `zonk`/`erase`.
fn elaborate_module_let(
    context: &mut Context,
    def: &Definition<Lowered>,
) -> Result<Reached, Error> {
    let name = def.name;
    let outer_site = context.set_checked_site(def.name);
    let checked = check_is_sort(context, &def.type_);
    let type_ = witness_head_checked(context, def, checked)?.0;

    // A witness declaration registers into the program-wide table as soon as its signature is known — *before* its body elaborates, so a recursive witness (a `Show(Tree)` whose fields show subtrees) can resolve through its own entry.
    if context.is_witness_declaration(&def.name) {
        let module = context.own_island(&def.name);
        register_witness(
            context,
            &def.name,
            &type_,
            def.universe_context.clone(),
            &module,
        )
        .map_err(|error| error.at_opt(def.type_.extent()))?;
    }

    context.enter_value(&def.kind);
    let (solved_from, checked_from) = (context.solutions_committed(), context.checked_mark());
    // A witness may resolve through its own table entry — the registration above exists to let it — so while its body elaborates it is a group of one, as `elaborate_members` elaborates a group: its own name is a local, which a body that names itself names it by and is bound over below, defined as its slot, read through once the body is in and descends ([`Context::within_group`], [`Settling`]). A read of its superclasses through the entry waits on the slot and is retried once the slot is filled, so it reads the registered witnesses there; what it parked drains while the local still stands for it.
    let own = context
        .is_witness_declaration(&def.name)
        .then(|| context.fresh(def.name.qualifier().map(Qualifier::last)));
    let body = match own {
        None => {
            let body = check(context, &def.body, type_.clone())?;
            context.sweep_parked()?;
            body
        }
        Some(own) => context.with_frame(|context| {
            context.assume(&own, &type_);
            let (slot, read) = context.fresh_rec_slot(&own, type_.clone());
            context.define_slot(&own, &read, Some(&def.kind));
            let settling = Settling {
                names: vec![own],
                types: vec![type_.clone()],
                slots: vec![slot],
            };
            let site = |_: &[usize]| ErasedSite::Recursive(vec![def.name]);
            context.within_group(vec![(def.name, own)], |context| {
                let body = check(context, &def.body, type_.clone())?;
                settling.settle(context, std::slice::from_ref(&body), &site)?;
                context.fill_rec_slot(slot, body.substitute(&[(own, read.clone())]));
                context.sweep_parked()?;
                // A witness that reads one of its own methods reads that method's term, so its body names itself only where a method reaches itself.
                let body =
                    own_methods_read(context, def.name, &zonk_solved_term_metas(context, &body));
                context.drain_parked()?;
                settling.close(context, std::slice::from_ref(&body), &site)?;
                Ok::<_, Error>(zonk_solved_term_metas(context, &body))
            })
        })?,
    };
    // Cross-definition value recursion is unexpressible outside a recursion by construction, so a witness whose body names itself becomes a group of one below.
    let recursive = own.is_some_and(|own| body.mentions_free(&own));

    if !recursive {
        // Define the *rebuilt* body at the *rebuilt* type, not the lowered ones: implicit-argument insertion saturates applications during elaboration, and the untyped reducer (type-level evaluation in later items' types) would meet a lowered form's under-applied calls and open a telescope at the wrong arity.
        context.define_declaring(&name, &type_, &body, &def.kind);
    }

    // What the declaration parked is settled before its levels close: a witness's was, above.
    if !context.is_witness_declaration(&def.name) {
        context.drain_parked()?;
    }

    let (universe_context, type_, body) = finalize_definition(context, &def.name, type_, body)?;
    let definition = Definition {
        name: def.name,
        kind: def.kind.clone(),
        universe_context: universe_context.clone(),
        proof: def.proof,
        // Stated where the item is published, over its final terms.
        value_sort: None,
        type_: type_.clone(),
        body: body.clone(),
    };
    // A witness whose body names itself is a recursive group of one, closed over the local it named itself by; its name is a member's, so a later item reducing a call of it meets the call and not a free name the certifier would refuse.
    let item = match own.filter(|_| recursive) {
        Some(own) => Item::Rec(RecItem::try_new(vec![(own, definition)]).map_err(Error::from)?),
        None => Item::Let(Box::new(definition)),
    };
    if context.holds_goals() {
        let types = (!context.is_witness_declaration(&def.name))
            .then(|| vec![(def.name, type_, universe_context)]);
        context.restore_checked_site(outer_site);
        return Ok(Reached::Holding { item, types });
    }

    // What the witness recorded while its own name was its local names it by its declaration from here on, as what a group stores outside itself does.
    if let Some(own) = own {
        let instance = universe_context.identity_instance();
        let declared = Term::instance(def.name, instance.clone());
        Outside {
            owned: &BTreeSet::from([def.name]),
            instance: &instance,
            locals: &[&own],
            declared: &[&declared],
        }
        .restate_recorded(context, solved_from, checked_from)?;
    }

    if let Item::Rec(rec) = &item {
        // Classified as the group it now is, not assumed total the way a `let` may be: a witness that evaluates itself descends on nothing, and the erasure obligations are entitled to know.
        let verdict = group_totality(context, rec.group())?;
        context.define_member(rec.member(0), &def.kind, !verdict.is_total());
        context.set_universe_context(&name, universe_context.clone());
        context.update_witness_scheme(&def.name, universe_context, type_);
        context.restore_checked_site(outer_site);

        record_definition_totalities(context, &rec.definitions(), verdict)?;
        record_applications(context, rec, verdict.is_unfounded())?;

        let vectors = member_vectors(context, rec, verdict)?;
        return Ok(Reached::Closed(item, vectors));
    }

    context.redeclare(&name, &type_);
    context.define_declaration(&name, &body, &def.kind);
    context.set_universe_context(&name, universe_context.clone());
    if context.is_witness_declaration(&def.name) {
        context.update_witness_scheme(&def.name, universe_context.clone(), type_.clone());
    }
    // Filed where the item is published, as the context's binding of the name is.
    let vectors = Vectors {
        variances: definition_variances(context, &universe_context, &type_, &body)?,
        field_variances: field_variances(&universe_context, &type_, &body),
        parameter_field: parameter_field(&type_, &body),
    };

    context.restore_checked_site(outer_site);

    // Classify now, so a later item's *written* type can be refused before it is reduced. A `let` is its own group, hence total as far as the group verdict is concerned.
    record_definition_totalities(context, &item.definitions(), Totality::Total)?;
    // How it applies its parameters, as a group's member files it, so a call through it is graded where it applies them; a reading that fails leaves it summarizing nothing, as a group's does, and a budget that runs out refuses the declaration for it.
    if let Some(Some(applications)) = definition_applications(context, &body).probed()? {
        context.record_definition_applications(&name, applications);
    }
    Ok(Reached::Closed(item, vec![(name, vectors)]))
}

/// Elaborate a `foreign` declaration: its type, which is all it states, elaborated as any definition's is, and its name brought into scope at it, bound to nothing.
///
/// Its type holds what the lowering made of the words it is written in and no term of its author's, so it writes no goal and names nothing of the unit's.
fn elaborate_module_foreign(
    context: &mut Context,
    foreign: &Foreign<Lowered>,
) -> Result<Reached, Error> {
    let name = foreign.name;
    let outer_site = context.set_checked_site(name);
    let type_ = check_is_sort(context, &foreign.type_())?.0;
    context.drain_parked()?;
    let (universe_context, type_) = finalize_signature(context, &name, type_)?;
    context.declare(&name, &type_);
    context.set_universe_context(&name, universe_context.clone());
    context.record_definition_totality(&name, Totality::Total);
    context.restore_checked_site(outer_site);

    let item = Item::Foreign(Box::new(Foreign::of_type(name, universe_context, &type_)));

    Ok(Reached::Closed(item, Vec::new()))
}

/// The entry `name` declares as the registry holds it, from where its item closed over its members: a family's, a record's, or a concept's with its record. `None` for a name that declares none.
fn registered(context: &Context, name: &Global) -> Option<Nominal> {
    if let Some(family) = context.induct_decl(name) {
        return Some(Nominal::Inductive(family.clone()));
    }
    let record = context.struct_decl(name)?.clone();

    Some(match context.concept(name) {
        Some(concept) => Nominal::Concept {
            concept: concept.clone(),
            record,
        },
        None => Nominal::Struct(record),
    })
}

/// The former `name`, of a nominal item, as the entry the registry holds for it now makes it ([`Made::former`]).
fn spelled(context: &Context, name: &Global) -> Made {
    let entry = registered(context, name).expect("a member of a nominal item declares an entry");

    Made::former(*name, &entry)
}

/// Type-check a nominal declaration — a family, a record or a concept, alone or in a group of one kind — by its entries alone, and return the item holding them as they came out.
///
/// **Inside its item a member is the item's binder, and it is its declaration once the item is whole.** Each member is a local at the type its former's signature elaborates to ([`Context::within_group`]), as a recursion's member is, so a domain written after it, a payload or a field names it and applies it, and nothing reads its cases or its fields: no registry holds an entry for it, since its entry is what the item is elaborating ([`elaborate_entries`]). Once every entry is elaborated each local gives way to its former as its entry spells it ([`Made::former`]), an application of one over its whole parameter list being the node (`documentation/design/theory/a-type-former-applied-in-full-is-its-node.md`), and the entries are registered, whole. The item's levels then close over its entries as a group's close over its signatures ([`close_group_levels`]), and each former is declared as its finished entry makes it.
///
/// **It is asked for its goals once its entries are elaborated, and one that holds any goes no further**: its entries are handed back as they stand ([`Reached::Holding`]).
fn elaborate_module_nominal(
    context: &mut Context,
    nominals: &Nominals<Lowered>,
) -> Result<Reached, Error> {
    let names = nominals
        .entries()
        .iter()
        .map(|(name, _)| *name)
        .collect::<Vec<_>>();
    // Where what the item records begins, so what it names of its members can be restated once they are declared.
    let solved_from = context.solutions_committed();
    let checked_from = context.checked_mark();
    let locals = names
        .iter()
        .map(|name| context.fresh(name.qualifier().map(Qualifier::last)))
        .collect::<Vec<_>>();
    let members = names
        .iter()
        .copied()
        .zip(locals.iter().copied())
        .collect::<Vec<_>>();
    let elaborated = context.with_frame(|context| {
        context.within_group(members.clone(), |context| {
            let (types, entries) = elaborate_entries(context, nominals, &locals)?;
            match context.holds_goals() {
                true => Ok((types, entries)),
                false => materialized(context, types, entries),
            }
        })
    });
    let (types, entries) = match elaborated {
        Ok(elaborated) => elaborated,
        Err(error) => {
            // The refusal is built here, to be read for the member it found no cases or fields of.
            let error = error.shown(context);

            return Err(match read_member(&error, &members) {
                Some(member) => error.being_declared(member),
                None => error,
            });
        }
    };

    if context.holds_goals() {
        return Ok(Reached::Holding {
            item: of_entries(&names, &entries),
            types: None,
        });
    }

    // No former's domains name a member: read once the entries are elaborated, while each names its siblings by their locals, and before the item's levels close.
    if let Some((indexed, member)) = indexed_by_its_group(&entries, &locals) {
        let (name, member) = (names[indexed], names[member]);
        return Err(Error::IndexedByItsGroup { name, member }.in_declaration([name]));
    }

    // The item is whole: each member's local gives way to its former as its entry spells it, whose domains name no member, and the entries are registered as the declarations they are from here on.
    let formers = names
        .iter()
        .zip(&entries)
        .map(|(name, entry)| Made::former(*name, entry).body)
        .collect::<Vec<_>>();
    let (local_refs, former_refs) = (
        locals.iter().collect::<Vec<_>>(),
        formers.iter().collect::<Vec<_>>(),
    );
    for (name, entry) in names.iter().zip(entries) {
        match entry {
            Nominal::Inductive(family) => {
                let family = family.with_cases(|case| {
                    case.rewritten(|payload| {
                        by_declaration(
                            context,
                            &local_refs,
                            &former_refs,
                            &BTreeSet::new(),
                            payload,
                        )
                    })
                });
                context.register_induct(name, family)?;
            }
            Nominal::Struct(record) | Nominal::Concept { record, .. } => {
                let arity = by_declaration(
                    context,
                    &local_refs,
                    &former_refs,
                    &BTreeSet::new(),
                    &record.arity,
                );
                context.register_struct(name, StructDecl { arity, ..record })?;
            }
        }
    }

    let universe_context = close_group_levels(context, &names, &types, &formers, &formers)?;

    // The members are monomorphic in their own universes, so every occurrence of a member in an entry denotes the item's own instance, which it carries from here on.
    let instance = universe_context.identity_instance();
    let owned = names.iter().copied().collect::<BTreeSet<_>>();
    let entered = Outside {
        owned: &owned,
        instance: &instance,
        locals: &[],
        declared: &[],
    };
    for name in &names {
        if let Some(family) = context.induct_decl(name).cloned() {
            let arity = entered.stamped(context, family.arity())?;
            let result_sort = zonk_sort(context, family.result_sort())?;
            let stored = family
                .with_arity(arity)
                .with_result_sort(result_sort)
                .try_with_cases(|case| {
                    case.try_rewritten(|payload| entered.stamped(context, payload))
                })?
                .with_universe_context(universe_context.clone());
            context.update_induct(name, stored);
        }
        if let Some(record) = context.struct_decl(name).cloned() {
            let arity = entered.stamped(context, &record.arity)?;
            let result_sort = zonk_sort(context, &record.result_sort)?;
            context.update_struct(
                name,
                StructDecl {
                    universe_context: universe_context.clone(),
                    arity,
                    result_sort,
                    ..record
                },
            );
        }
    }

    // Each former as its finished entry makes it, at the item's universes: what the item recorded while its members were locals names each by it from here on, and it is total by construction.
    let formers = names
        .iter()
        .map(|name| spelled(context, name))
        .collect::<Vec<_>>();
    let declared = formers
        .iter()
        .map(|former| &former.body)
        .collect::<Vec<_>>();
    Outside {
        owned: &owned,
        instance: &instance,
        locals: &local_refs,
        declared: &declared,
    }
    .restate_recorded(context, solved_from, checked_from)?;
    for (name, former) in names.iter().zip(&formers) {
        context.declare(name, &former.type_);
        context.define_made(name, &former.body);
        context.set_universe_context(name, universe_context.clone());
        context.record_definition_totality(name, Totality::Total);
    }
    // A later item may compare two instances of a declaration this item declares, so each one's variance is settled here, with the formers defined and the entries stamped.
    record_variances(context, &names)?;

    let entries = names
        .iter()
        .map(|name| registered(context, name).expect("a nominal item's name declares an entry"))
        .collect::<Vec<_>>();

    // A former files its vectors once its entry is published, read off what the entry makes of it.
    Ok(Reached::Closed(of_entries(&names, &entries), Vec::new()))
}

/// The nominal item declaring each of `names` by its entry, in step.
fn of_entries(names: &[Global], entries: &[Nominal]) -> Item {
    Item::Nominal(Nominals::new(
        names.iter().copied().zip(entries.iter().cloned()).collect(),
    ))
}

/// A nominal item's members elaborated, each named by its local ([`Context::within_group`]): every former's signature, in the order they are written, the member in scope from its own on; every entry, its cases or its fields naming the members by those locals ([`elaborate_family`], [`elaborate_record`]); and whatever they parked, drained, so what is solved of them is what will be. Nothing is closed: [`materialized`] does that, of an item that holds no goal.
fn elaborate_entries(
    context: &mut Context,
    nominals: &Nominals<Lowered>,
    locals: &[Free],
) -> Result<(Vec<Term>, Vec<Nominal>), Error> {
    // Each member's signature, in the order they are written: a domain reads the members written before it, and the item is refused where one does ([`indexed_by_its_group`]).
    let mut signatures = Vec::with_capacity(locals.len());
    for ((name, lowered), local) in nominals.entries().iter().zip(locals) {
        let outer_site = context.set_checked_site(*name);
        // A member's type is that member's own: a proof written in it credits the member's binders, and it is judged where the member is declared.
        let (type_, levels) = context.within_member(name, |context| {
            check_former_type(context, &Made::former(*name, lowered).type_)
        })?;
        // In scope from its own signature on, at the type it elaborated to, as a group's member is.
        context.assume(local, &type_);
        context.restore_checked_site(outer_site);
        signatures.push((type_, levels));
    }

    // Each entry's constructors or fields, once every member is in scope: a payload or a field may name any of them.
    let mut entries = Vec::with_capacity(locals.len());
    for ((name, lowered), (type_, levels)) in nominals.entries().iter().zip(&signatures) {
        let outer_site = context.set_checked_site(*name);
        let entry = context.within_member(name, |context| {
            elaborate_entry_of(context, name, lowered, type_, levels)
        })?;
        context.restore_checked_site(outer_site);
        entries.push(entry);
    }
    context.drain_parked()?;

    let types = signatures.into_iter().map(|(type_, _)| type_).collect();
    Ok((types, entries))
}

/// The signatures and the entries of a nominal item ([`elaborate_entries`]) with what is solved of them materialized, before the item closes, as a group's members are: what a solution spells is in the entry its local gives way in.
fn materialized(
    context: &mut Context,
    types: Vec<Term>,
    entries: Vec<Nominal>,
) -> Result<(Vec<Term>, Vec<Nominal>), Error> {
    let types = types
        .iter()
        .map(|type_| zonk_solved_term_metas(context, type_))
        .collect();
    let entries = entries
        .into_iter()
        .map(|entry| {
            let zonked = |context: &mut Context, record: StructDecl| {
                let arity = zonk_arity(context, &record.arity)?;
                let result_sort = zonk_sort(context, &record.result_sort)?;
                Ok::<_, Error>(StructDecl {
                    arity,
                    result_sort,
                    ..record
                })
            };
            Ok(match entry {
                Nominal::Inductive(family) => {
                    let arity = zonk_solved_term_metas(context, family.arity());
                    Nominal::Inductive(family.with_arity(arity).with_cases(|case| {
                        case.rewritten(|payload| zonk_solved_term_metas(context, payload))
                    }))
                }
                Nominal::Struct(record) => Nominal::Struct(zonked(context, record)?),
                Nominal::Concept { concept, record } => Nominal::Concept {
                    concept,
                    record: zonked(context, record)?,
                },
            })
        })
        .collect::<Result<Vec<_>, Error>>()?;

    Ok((types, entries))
}

/// The member among `members`, a group's each beside the local it is named by, that `term` is or applies: the one whose local stands at the head of its calls.
pub fn member_applied<'a>(
    members: &'a [(Global, Free)],
    term: &Term,
) -> Option<&'a (Global, Free)> {
    let mut head = term;
    while let Subterm::Apply(apply) = &**head {
        head = &apply.head;
    }
    let Subterm::Var(variable) = &**head else {
        return None;
    };
    let local = variable.as_free()?;

    members.iter().find(|(_, member)| member == local)
}

/// The binder of the member of the item being declared, one of `members`, whose cases or fields the refusal `error` found none of: the member the type a match or a projection was refused at applies, the member a construction named, or the member a name met unbound is a case or a method of. `None` for any other refusal.
fn read_member(error: &Error, members: &[(Global, Free)]) -> Option<Free> {
    let named = |name: &Global| members.iter().find(|(member, _)| member == name);
    let member = match error.raised() {
        Error::NotAInductType { reduced, .. } | Error::NotATuple { reduced, .. } => {
            member_applied(members, reduced.held())
        }
        Error::UnknownDeclaration { name } => named(name),
        Error::UnboundVariable { term, why: None } => match &**term.held() {
            // A method is named by its concept, and a case under its family.
            Subterm::Instance(instance) => named(&instance.name).or_else(|| {
                let family = instance.name.qualifier()?.without_last();

                named(&Global::Authored(family))
            }),
            _ => None,
        },
        _ => None,
    };

    member.map(|(_, local)| *local)
}

/// The vectors the former `former` files, as a definition of its type and body does: what a later item compares two of its instances by before either is unfolded.
fn former_vectors(context: &mut Context, former: &Made) -> Result<Vectors, Error> {
    Ok(Vectors {
        variances: definition_variances(
            context,
            &former.universe_context,
            &former.type_,
            &former.body,
        )?,
        field_variances: field_variances(&former.universe_context, &former.type_, &former.body),
        parameter_field: parameter_field(&former.type_, &former.body),
    })
}

/// Close the levels of a declaration whose members are `names`, their signatures `types` and their values `bodies`, `unfolded` those of `bodies` whose levels are their callers' ([`body_is_unfolded_to`]), and hand back the context they are generalized under.
///
/// The declaration's interface is its members' signatures and registry telescopes; levels reachable only through a member body are internal and minimized rather than generalized, and so are the levels of a member's result sort that no member's domain mentions — see [`result_sort_only_metas`]. The rule is the one [`finalize_definition`] applies, read over the members: a level one member keeps in its interface stays there for all of them, since they share a context, and only a level every member confines to its result sort is determined. A declaration of one member is then generalized exactly as the same signature would be as a `let`, which is what keeps the path a definition takes from showing in its scheme.
fn close_group_levels(
    context: &mut Context,
    names: &[Global],
    types: &[Term],
    bodies: &[Term],
    unfolded: &[Term],
) -> Result<UniverseContext, Error> {
    let mut interface = types
        .iter()
        .flat_map(|type_| context.universe_metas_in(type_))
        .collect::<BTreeSet<_>>();
    let mut determined = BTreeSet::new();
    let mut kept = BTreeSet::new();
    for type_ in types {
        let member_determined = result_sort_only_metas(context, type_);
        for meta in context.universe_metas_in(type_) {
            if !member_determined.contains(&meta) {
                kept.insert(meta);
            }
        }
        determined.extend(member_determined);
    }
    determined.retain(|meta| !kept.contains(meta));
    interface.retain(|meta| !determined.contains(meta));
    let mut internal = bodies
        .iter()
        .flat_map(|body| context.universe_metas_in(body))
        .collect::<BTreeSet<_>>();
    internal.extend(determined.iter().copied());
    let mut compared = sort_family_levels(context, names, &mut interface, &mut internal);
    for type_ in types {
        compared.extend(compared_levels(context, type_));
    }
    // A member that answers a type is read as a `let` that does: what its body holds joins the interface, held.
    for body in unfolded {
        let held = body_levels(context, body, &determined);
        interface.extend(held.iter().copied());
        compared.extend(held);
    }

    let owned = names.iter().copied().collect::<BTreeSet<_>>();
    context.finalize_universe_metas(&owned, interface, internal, compared)
}

/// Type-check a recursion and return its rebuilt structural group. The group is opened at one fresh local a member, which the members name one another by while they elaborate ([`Context::within_group`]): the group's own binder, over which the output closes them into one [`RecItem`], publishing each export as its folded structural member. A term the group stores outside itself — a registry entry, a solution — names a member by its declaration instead, at the group's own instance.
fn elaborate_module_rec(context: &mut Context, rec: &RecItem<Lowered>) -> Result<Reached, Error> {
    // Where what the group records begins, so what it names of the group can be restated once it has an instance.
    let solved_from = context.solutions_committed();
    let checked_from = context.checked_mark();
    let locals = rec
        .exports()
        .iter()
        .map(|definition| context.fresh(definition.name.qualifier().map(Qualifier::last)))
        .collect::<Vec<_>>();
    let defs = rec.opened(&locals.iter().map(Lowered::free_var).collect::<Vec<_>>());
    let members = defs
        .iter()
        .map(|def| def.name)
        .zip(locals.iter().copied())
        .collect::<Vec<_>>();
    let ElaboratedMembers {
        types,
        bodies,
        unfolded,
    } = context.with_frame(|context| {
        context.within_group(members, |context| {
            elaborate_members(context, &defs, &locals)
        })
    })?;

    let names = defs.iter().map(|def| def.name).collect::<Vec<_>>();
    let universe_context = close_group_levels(context, &names, &types, &bodies, &unfolded)?;
    let owned = names.iter().copied().collect::<BTreeSet<_>>();

    // The group's members are monomorphic in their own universes, so every occurrence of a member in a signature or a body denotes the group's own instance, which it carries from here on.
    let instance = universe_context.identity_instance();
    let declared = defs
        .iter()
        .map(|def| Term::instance(def.name, instance.clone()))
        .collect::<Vec<_>>();
    let (local_refs, declared_refs) = (
        locals.iter().collect::<Vec<_>>(),
        declared.iter().collect::<Vec<_>>(),
    );
    let outside = Outside {
        owned: &owned,
        instance: &instance,
        locals: &local_refs,
        declared: &declared_refs,
    };

    let types = types
        .iter()
        .map(|type_| outside.stamped(context, type_))
        .collect::<Result<Vec<_>, _>>()?;
    let bodies = bodies
        .iter()
        .map(|body| outside.stamped(context, body))
        .collect::<Result<Vec<_>, _>>()?;
    let definitions = defs
        .iter()
        .zip(types)
        .zip(bodies)
        .map(|((def, type_), body)| Definition {
            name: def.name,
            kind: def.kind.clone(),
            universe_context: universe_context.clone(),
            proof: def.proof,
            value_sort: None,
            type_,
            body,
        })
        .collect::<Vec<_>>();
    let rec = RecItem::try_new(locals.iter().copied().zip(definitions).collect())?;
    if context.holds_goals() {
        let witness = names
            .iter()
            .any(|name| context.is_witness_declaration(name));
        let types = match witness {
            true => None,
            false => Some(outside.declared_types(context, &rec)?),
        };
        return Ok(Reached::Holding {
            item: Item::Rec(rec),
            types,
        });
    }

    outside.restate_recorded(context, solved_from, checked_from)?;
    // Classified whole, and before a member is defined: its members may mention each other, so no member's verdict is settled until the group's descent is, and one of a group that does not descend is defined with nothing to unfold to.
    let group = group_totality(context, rec.group())?;

    for (index, definition) in rec.exports().iter().enumerate() {
        let name = definition.name;
        let member = rec.member(index);
        let type_ = member.type_.clone();
        context.define_member(member, &definition.kind, !group.is_total());
        context.set_universe_context(&name, universe_context.clone());
        if context.is_witness_declaration(&definition.name) {
            context.update_witness_scheme(&definition.name, universe_context.clone(), type_);
        }
    }

    record_definition_totalities(context, &rec.definitions(), group)?;
    record_applications(context, &rec, group.is_unfounded())?;

    let vectors = member_vectors(context, &rec, group)?;
    Ok(Reached::Closed(Item::Rec(rec), vectors))
}

/// Each member's vectors, read off its value as a `let`'s are off its body: its value is its name, which the variance walk reads by the least fixpoint of the group's unfolding where the group terminates, read once for the group with nothing reduced ([`group_levels`]) for a member that answers no type; a group not known to terminate is read as written. Two instances of a member apart in a level only its parameters' types state are then one before either unfolds, as the certifier finds them.
fn member_vectors(
    context: &mut Context,
    rec: &RecItem,
    totality: Totality,
) -> Result<Vec<(Global, Vectors)>, Error> {
    let universe_context = rec.universe_context().clone();
    let group = group_levels(rec.group(), totality);
    rec.exports()
        .iter()
        .enumerate()
        .map(|(index, definition)| {
            let named = rec.recursion().at(universe_context.identity_instance());
            let (type_, value) = (named.member_type(index), named.name(index));
            let vectors = Vectors {
                variances: member_variances(
                    context,
                    &universe_context,
                    &type_,
                    &value,
                    group.as_ref(),
                )?,
                field_variances: field_variances(&universe_context, &type_, &value),
                parameter_field: parameter_field(&type_, &value),
            };
            Ok((definition.name, vectors))
        })
        .collect()
}

/// Record how each member of `rec` applies its parameters, as the certifier files it of the group it certifies. A reading that fails leaves the group summarizing nothing, which grades a call through it as no summary does, and a budget that runs out refuses the group for it. An item whose recursion does not descend summarizes nothing either, as `unfounded` says: it stands on a value of what it answers, which may apply a parameter its text never does, so a caller told that nothing applies it would be held to descend by the very call the value makes.
fn record_applications(context: &mut Context, rec: &RecItem, unfounded: bool) -> Result<(), Error> {
    if unfounded {
        return Ok(());
    }
    let Some(applied) = group_applications(context, rec.group()).probed()? else {
        return Ok(());
    };
    for (definition, applications) in rec.exports().iter().zip(applied) {
        context.record_definition_applications(&definition.name, applications);
    }
    Ok(())
}

/// How a declaration that closes over its members' locals names them in what it stores outside itself: by their declarations, at its own instance ([`Outside::stored`]).
struct Outside<'o> {
    /// The members' declarations, whose nominal forms the declaration's instance is stamped on.
    owned: &'o BTreeSet<Global>,
    /// The declaration's own instance.
    instance: &'o Universes,
    /// The members' locals, each in the place of its declaration below.
    locals: &'o [&'o Free],
    /// The members' declarations at `instance`.
    declared: &'o [&'o Term],
}

impl Outside<'_> {
    /// `value` with the members' families' nominal forms at the declaration's own instance: the members are monomorphic in their own universes, and the forms were elaborated before the parameters existed, so they carry no instance until this gives them one. Its levels are zonked on the way.
    fn stamped<B: Bound>(&self, context: &Context, value: &B) -> Result<B, Error> {
        Ok(stamp_declaration_instance(
            &context.zonk_universe_levels(value)?,
            self.owned,
            self.instance,
        ))
    }

    /// `value`, a term stored outside the declaration, [`stamped`](Self::stamped) and naming each member by its declaration where the declaration's own terms name it by its local, or by its filled slot ([`by_declaration`]): a registry entry, a solution, a settled term, each read once the declaration has closed over its members.
    fn stored<B: Bound>(
        &self,
        context: &Context,
        settled: &BTreeSet<MetavarId>,
        value: &B,
    ) -> Result<B, Error> {
        Ok(by_declaration(
            context,
            self.locals,
            self.declared,
            settled,
            &self.stamped(context, value)?,
        ))
    }

    /// Each member of `rec`, a group that goes no further than its goals, at the type it is declared by: with what is solved of it materialized, and [`stored`](Self::stored) then, since a body may have solved a metavariable of it to a term that names a member by its local.
    fn declared_types(
        &self,
        context: &Context,
        rec: &RecItem,
    ) -> Result<Vec<(Global, Term, UniverseContext)>, Error> {
        rec.definitions()
            .iter()
            .map(|definition| {
                let type_ = zonk_solved_term_metas(context, &definition.type_);
                Ok((
                    definition.name,
                    self.stored(context, &BTreeSet::new(), &type_)?,
                    definition.universe_context.clone(),
                ))
            })
            .collect()
    }

    /// The solutions committed since `solved_from` and the terms settled since `checked_from`, each [`stored`](Self::stored): what the declaration recorded while its members were locals, which a later zonk, the obligations and the reports read once it has closed. `Eq()(a, a)` in a constructor's payload solves `Eq`'s `@A` to the member's reduct from before its generalization, with no instance, and `Eq()`'s recorded type carries it into the proof-totality check.
    ///
    /// One pass across the solutions and one across the terms, as [`Context::settle_checked`] makes one: a type nested deep is recorded at each of its layers, and restated apart they would cost the sum of their sizes.
    fn restate_recorded(
        &self,
        context: &mut Context,
        solved_from: usize,
        checked_from: usize,
    ) -> Result<(), Error> {
        let (ids, solutions) = context
            .solutions_since(solved_from)
            .into_iter()
            .unzip::<_, _, Vec<_>, Vec<_>>();
        let settled = ids.iter().copied().collect::<BTreeSet<_>>();
        let stored = self.stored(context, &settled, &solutions)?;
        let restamped = ids
            .into_iter()
            .zip(solutions.iter().zip(stored))
            .filter(|(_, (solution, stored))| *solution != stored)
            .map(|(id, (_, stored))| (id, stored))
            .collect();
        context.restamp_solutions(restamped);

        context.restate_checked(checked_from, |context, held| {
            self.stored(context, &settled, held)
        })
    }
}

/// `value` naming each of the members `locals` by its declaration, `declared` in step, where it names the member by its local, or by its filled slot: what a declaration's term is once the declaration has closed over its members.
///
/// A member's local is defined as its slot while the bodies are checked, so a term read by value there, a `let`'s binding as the obligations read it or a block's type, holds the slot where the member's local stood ([`Context::by_value`]); the zonk would spell it as the local once the declaration has closed over it, which nothing reads as the declaration then. An occurrence keeps its place, which a report about the member reads, and a call of a member is its declaration at the call ([`ClosedOver::called`]); a local in a metavariable's spine, which holds none, is asked for by itself, as no rewrite of occurrences reaches one.
///
/// **A solved metavariable under its own binders stands as it is**, where it is one of `settled`, those whose solutions are restated beside `value`: whoever reads it next takes its solution as that stands, and nothing of its spine. A spine names every binder it was born under, the members among them, and a body has one for each scope it leaves a hole in, so a recursion that rewrote each would close in the square of its members.
fn by_declaration<B: Bound>(
    context: &Context,
    locals: &[&Free],
    declared: &[&Term],
    settled: &BTreeSet<MetavarId>,
    value: &B,
) -> B {
    let named = locals
        .iter()
        .zip(declared)
        .map(|(local, declared)| (**local, (*declared).clone()))
        .collect::<Vec<_>>();
    let slots = context
        .filled_rec_slots_of(locals)
        .into_iter()
        .filter_map(|(slot, local)| {
            let (_, declared) = named.iter().find(|(member, _)| *member == local)?;
            Some((slot, declared.clone()))
        })
        .collect::<Vec<_>>();

    Rc::new(ClosedOver {
        names: Names::new(locals.iter().map(|local| **local)),
        named,
        slots,
        settled: settled.clone(),
    })
    .occurrences(value)
}

/// The members a declaration has closed over, each with its declaration: by the local its terms name it by, and by the slot the local was defined as where one was filled.
struct ClosedOver {
    named: Vec<(Free, Term)>,
    slots: Vec<(MetavarId, Term)>,
    /// The locals, as a term is asked whether it mentions any.
    names: Names,
    /// The metavariables whose solutions are restated beside the terms that hold them ([`by_declaration`]).
    settled: BTreeSet<MetavarId>,
}

impl ClosedOver {
    /// `value` with each member it names as the member's declaration ([`ClosedOver::declared`]).
    fn occurrences<B: Bound>(self: &Rc<Self>, value: &B) -> B {
        let closed = Rc::clone(self);

        value.traverse(&mut Visit::renaming_shared(
            &mut |_, var| {
                self.named_by(var.as_free()?)
                    .map(|declared| (**declared).clone())
            },
            Box::new(move |_, term| closed.declared(term)),
        ))
    }

    /// The declaration of the member whose local `local` is.
    fn named_by(&self, local: &Free) -> Option<&Term> {
        let (_, declared) = self.named.iter().find(|(member, _)| member == local)?;

        Some(declared)
    }

    /// The declaration of the member `term` is, by its local or by its filled slot.
    fn member(&self, term: &Term) -> Option<&Term> {
        match &**term {
            Subterm::Var(var) => self.named_by(var.as_free()?),
            Subterm::Metavar(metavar) => {
                let (_, declared) = self.slots.iter().find(|(slot, _)| *slot == metavar.id)?;

                Some(declared)
            }
            _ => None,
        }
    }

    /// What `term` is as a whole, where the walk need not enter it: a member as its declaration, at the place the member was named; a member's calls as its declaration called ([`ClosedOver::called`]); and a term that names no member as it stands.
    fn declared(self: &Rc<Self>, term: &Term) -> Option<Term> {
        if let Some(declared) = self.member(term) {
            return Some(placed(declared.clone(), term));
        }
        if !(term.mentions_any(&self.names) || (!self.slots.is_empty() && term.has_metavar())) {
            return Some(term.clone());
        }
        if let Subterm::Metavar(metavar) = &**term
            && metavar.spine.is_identity()
            && self.settled.contains(&metavar.id)
        {
            return Some(term.clone());
        }

        self.called(term)
    }

    /// `term`, a member's calls, as the member's declaration at each of them in turn, the innermost first: a former's lambda at a call that fills it is its body at the call's arguments, so a former called in full is its node, and any other declaration is applied.
    ///
    /// **The node is built here.** A term made as a former's lambda applied is made the node only where the arguments before the lambda's binders are closed (`curios_core::former_eta`), and a payload names its family's parameters by their indices: `Member(T)(x, l)` under `T`'s binder would be stored as the lambda over the family's indices applied. Opening the lambda at the call takes no reading of what it is a lambda of.
    fn called(self: &Rc<Self>, term: &Term) -> Option<Term> {
        let mut calls = Vec::new();
        let mut head = term;
        while let Subterm::Apply(apply) = &**head {
            calls.push((head, apply));
            head = &apply.head;
        }
        let declared = placed(self.member(head)?.clone(), head);

        Some(
            calls
                .into_iter()
                .rev()
                .fold(declared, |made, (call, apply)| {
                    let arguments = apply
                        .arguments
                        .iter()
                        .map(|argument| Argument {
                            term: recurse(|| self.occurrences(&argument.term)),
                            plicity: argument.plicity,
                        })
                        .collect::<Vec<_>>();
                    let made = match &*made {
                        Subterm::Func(Func { telescope }) if telescope.len() == arguments.len() => {
                            let terms = arguments
                                .iter()
                                .map(|argument| &argument.term)
                                .collect::<Vec<_>>();

                            telescope.open(&terms)
                        }
                        _ => Term::from(Subterm::Apply(Apply {
                            head: made,
                            arguments,
                        })),
                    };

                    placed(made, call)
                }),
        )
    }
}

/// `term` at the place `at` stands at, where `at` has one.
fn placed(term: Term, at: &Term) -> Term {
    match at.extent() {
        Some(extent) => term.with_extent(extent),
        None => term,
    }
}

/// What a group's members elaborate to, what is solved of them materialized.
struct ElaboratedMembers {
    types: Vec<Term>,
    bodies: Vec<Term>,
    /// Those of `bodies` whose levels are their callers' ([`body_is_unfolded_to`]).
    unfolded: Vec<Term>,
}

/// A group's members elaborated, each named by its local ([`Context::within_group`]): every signature, the member in scope from its own on; every body, reading its siblings' signatures through their slots; and whatever they parked, drained, so the group closes over finished terms and no hole in it is filled once it has closed.
fn elaborate_members(
    context: &mut Context,
    defs: &[Definition<Lowered>],
    locals: &[Free],
) -> Result<ElaboratedMembers, Error> {
    let mut types = Vec::with_capacity(defs.len());
    for (def, local) in defs.iter().zip(locals) {
        // A member's type is that member's own: a proof written in it credits the member's binders, and it is judged where the member is declared.
        let type_ = context
            .within_member(&def.name, |context| {
                let checked = check_is_sort(context, &def.type_);
                witness_head_checked(context, def, checked)
            })?
            .0;
        // In scope from its own signature on, at the type it elaborated to: a signature reads the members written before it, and no type is judged before it is elaborated.
        context.assume(local, &type_);
        types.push(type_);
    }

    // A `satisfy … and …` group registers every member's signature before any body elaborates, as `elaborate_module_let` does for one witness: the bodies resolve through one another's entries, and through their own.
    for (def, type_) in defs.iter().zip(&types) {
        if context.is_witness_declaration(&def.name) {
            let module = context.own_island(&def.name);
            register_witness(
                context,
                &def.name,
                type_,
                def.universe_context.clone(),
                &module,
            )
            .map_err(|error| error.at_opt(def.type_.extent()))?;
        }
    }

    // Each member's name is defined as its slot while the bodies are checked, so a body reads a sibling through one. A slot reads through once every body is in and the recursion ends ([`Settling`]): a reading of a member parks on it until then, and waits for good where the recursion does not end.
    let mut slots = Vec::with_capacity(defs.len());
    let mut through = Vec::with_capacity(defs.len());
    for ((def, local), type_) in defs.iter().zip(locals).zip(&types) {
        let (id, slot) = context.fresh_rec_slot(local, type_.clone());
        context.define_slot(local, &slot, Some(&def.kind));
        slots.push(id);
        through.push((*local, slot));
    }
    let read = types
        .iter()
        .map(|type_| type_.substitute(&through))
        .collect::<Vec<_>>();
    for (local, type_) in locals.iter().zip(&read) {
        context.reassume(local, type_);
    }
    let site = |members: &[usize]| {
        ErasedSite::Recursive(
            members
                .iter()
                .filter_map(|member| defs.get(*member))
                .map(|def| def.name)
                .collect(),
        )
    };
    let settling = Settling {
        names: locals.to_vec(),
        types: types.clone(),
        slots,
    };

    let mut bodies = Vec::with_capacity(defs.len());
    for (def, type_) in defs.iter().zip(&read) {
        let outer_site = context.set_checked_site(def.name);
        context.enter_value(&def.kind);
        let body = context.within_member(&def.name, |context| {
            check(context, &def.body, type_.clone())
        })?;
        context.restore_checked_site(outer_site);
        bodies.push(body);
    }
    settling.settle(context, &bodies, &site)?;
    for (slot, body) in settling.slots.iter().zip(&bodies) {
        context.fill_rec_slot(*slot, body.substitute(&through));
    }
    context.retry_parked()?;
    context.drain_parked()?;
    // Before the members are defined into the context, because the shape this refuses makes reducing a *use* of one of them unfold without end.
    settling.close(context, &bodies, &site)?;

    // Materialized before the group closes: what a solution spells as a member's slot becomes the member's local here, while the group's binder can still close over it.
    let types = types
        .iter()
        .map(|type_| zonk_solved_term_metas(context, type_))
        .collect();
    let bodies = bodies
        .iter()
        .map(|body| zonk_solved_term_metas(context, body))
        .collect::<Vec<_>>();
    // Asked while a signature reads the members it calls through their slots: past this frame a member is a name with no value.
    let mut unfolded = Vec::new();
    for (type_, body) in read.iter().zip(&bodies) {
        if body_is_unfolded_to(context, type_, body)? {
            unfolded.push(body.clone());
        }
    }

    Ok(ElaboratedMembers {
        types,
        bodies,
        unfolded,
    })
}

/// The entry of `name`, a member of a nominal item, from what it was lowered to, its former typed `type_` at `levels`.
fn elaborate_entry_of(
    context: &mut Context,
    name: &Global,
    lowered: &Nominal<Lowered>,
    type_: &Term,
    levels: &[Level],
) -> Result<Nominal, Error> {
    match lowered {
        Nominal::Inductive(family) => {
            // A family's first call is its indices where it takes no parameter.
            let levels = &levels[..family.param_count().min(levels.len())];
            elaborate_family(context, name, family, type_, levels).map(Nominal::Inductive)
        }
        Nominal::Struct(record) => {
            elaborate_record(context, name, record, type_, levels).map(Nominal::Struct)
        }
        Nominal::Concept { record, .. } => {
            let record = elaborate_record(context, name, record, type_, levels)?;
            let concept = context
                .concept(name)
                .cloned()
                .expect("a concept's edges are registered before its item elaborates");

            Ok(Nominal::Concept { concept, record })
        }
    }
}

/// The first member of a nominal item whose former's domains, a family's parameters and indices or a record's or a concept's parameters, name a member of the item, beside the member they name, each by its position: read off the entries as they elaborated, where a member is named by its local, one of `locals` in step. Positivity walks no index binder type, which is sound only because nothing the item declares stands there, and a family indexed by a family it is declared with is induction-induction, which no decision admits ([`Error::IndexedByItsGroup`]).
fn indexed_by_its_group(entries: &[Nominal], locals: &[Free]) -> Option<(usize, usize)> {
    entries.iter().enumerate().find_map(|(indexed, entry)| {
        let domains = entry.former_domains();
        locals
            .iter()
            .position(|local| domains.iter().any(|domain| domain.mentions_free(local)))
            .map(|member| (indexed, member))
    })
}

/// The span the elaborator opens over each top-level item, grouped by the item.
pub const DECLARATION: &str = "declaration";

/// Elaborate one persistent module item and perform every item-boundary obligation. Both module drivers use this path so universe transactions, parked work, witnesses, privacy islands, and error attribution cannot drift.
///
/// One attempt: what it returns stands only where the attempt read nothing unfinished, which [`Demand`] asks the context after it.
///
/// **An item is published as it finishes.** What it elaborated to is zonked, strictly, and the context is made to hold that — the bindings of its names, its registry entries, the terms it recorded — so nothing of the state it elaborated in is left for another declaration to read, the next one elaborating in a state of its own ([`Context::attempt`]). A hole it left unsolved is its own refusal, raised where it stands.
///
/// **What is decided of it over its final terms is decided here, once** ([`settle_published`]): the polarity vectors of the entries it declares, that the variance vectors they carry claim no more than their telescopes grant, each definition's totality, and its two erasure obligations. No pass over the unit decides any of them again.
///
/// **An item that wrote a goal is held.** Its goals are found here and reported once every declaration of the unit has finished, in the state it elaborated in, which is the only one that knows them ([`Holding`]). It is published by its types alone ([`Context::publish_held`]), so the declarations that read it elaborate and report their own.
fn elaborate_module_item(context: &mut Context, item: &Item<Lowered>) -> Result<Elaborated, Error> {
    profile!("elaborate_module_item");
    let declared = item.declared_names();
    let owner = declared.first();

    // One span per top-level item, aggregated per item rather than across all of them: the fixed prelude is over a thousand declarations whose costs differ by three orders of magnitude, and a single averaged row cannot say which one a pass is actually spending on.
    profile!(DECLARATION, group = &item.keyed());

    // The step budget is per declaration, so it is restored here rather than drained across the module: whether this item typechecks must not depend on how much the items before it happened to spend.
    context.restore_budget();
    context.enter_item(owner.copied());
    let recorded = context.checked_mark();

    let reached = match item {
        Item::Nominal(nominals) => elaborate_module_nominal(context, nominals),
        Item::Let(definition) => elaborate_module_let(context, definition),
        Item::Rec(rec) => elaborate_module_rec(context, rec),
        Item::Foreign(foreign) => elaborate_module_foreign(context, foreign),
    }
    // Attribute *every* failure to the item that caused it, not only universe invariants. A whole-module diagnostic with no declaration name — an exhausted budget or an effect reduced at the type level — costs a full prelude rebuild to localize, which is the expensive way to learn one string.
    .map_err(|error| error.in_declaration(declared.iter().copied()))?;

    context
        .drain_parked()
        .map_err(|error| error.in_declaration(declared.iter().copied()))?;
    context.close_qualities();
    context.finish_universe_transaction();

    let (elaborated, vectors) = match reached {
        Reached::Closed(elaborated, vectors) => (elaborated, vectors),
        Reached::Holding { item: held, types } => {
            let written = goals_written(item);
            let sites = context
                .goals()
                .into_iter()
                .map(|id| {
                    let owner = written.get(&id).expect("an item's goal is written in it");

                    (id, Some(*owner))
                })
                .collect::<Vec<_>>();
            // Each goal is a hole the item closes on, judged as the close judges one it reports.
            for (id, _) in &sites {
                context.judge_unsolved(*id, &MetavarOrigin::Goal);
            }
            // No obligation is read off a term that holds a goal: the unit is refused for the goal.
            context.truncate_checked(recorded);
            // What holds a goal in its own type is taken out, as a type is, and what reads it is withheld.
            let published = match types {
                Some(types) => context
                    .publish_held(types)
                    .map_err(|error| error.in_declaration(declared.iter().copied()))?,
                None => false,
            };

            return Ok(Elaborated::Held {
                item: held,
                sites,
                published,
            });
        }
    };

    let mut published = zonk_published(context, &elaborated)
        .map_err(|error| error.in_declaration(declared.iter().copied()))?;
    // Each binder says whether it binds a proof before any declaration can read it: the closed machine reads that where it substitutes.
    state_proof_binders(context, &mut published)
        .map_err(|error| error.in_declaration(declared.iter().copied()))?;
    context.publish(&published);
    for definition in published.item.definitions() {
        if let Some((_, vectors)) = vectors.iter().find(|(name, _)| *name == definition.name) {
            context.record_vectors(&definition.name, &definition.type_, vectors);
        }
    }
    for former in published.item.formers() {
        let vectors = former_vectors(context, &former)
            .map_err(|error| error.in_declaration(declared.iter().copied()))?;
        context.record_vectors(&former.name, &former.type_, &vectors);
    }
    context
        .settle_checked(recorded)
        .map_err(|error| error.in_declaration(declared.iter().copied()))?;
    // An attempt that read something unfinished is void whatever it concludes, so nothing is decided of what it published.
    // An obligation the item breaks is the item's as much as a refusal of it is, and is reported under its name.
    let obligations = match context.needs_nothing() {
        true => settle_published(context, &mut published, recorded)
            .map_err(|error| error.in_declaration(declared.iter().copied()))?
            .into_iter()
            .map(|error| {
                error
                    .settled(context)
                    .in_declaration(declared.iter().copied())
            })
            .collect(),
        false => Vec::new(),
    };

    Ok(Elaborated::Published {
        item: published.item,
        obligations,
    })
}

/// Decide what a published declaration's cells hold beyond its terms, and hand back the erasure obligations it breaks: the polarity vector of each entry it declares, written on the entry; that the variance vector each carries claims no irrelevance its final telescopes deny; each definition's totality, recorded for the unit to file; and type totality and proof totality over the item's positions and the terms recorded since `recorded`, which are taken.
///
/// **Here, and nowhere after.** Each of these is a cell of the declaration, written once, by it, before any other declaration reads it (`documentation/design/compilation/a-declaration-is-a-function-of-what-it-reads.md`): every declaration it reads has finished, so what the analyses meet outside it is final, and nothing that finishes later can mention it into a different answer. A pass over the unit would decide them a second time, on a budget every declaration of the unit shares.
///
/// **Each judgment spends a budget restored for it**, as the item's elaboration does, so whether one fits is a fact about this declaration and never about what the others cost.
///
/// The obligations are handed back rather than raised, for the reason [`elaborate_and_zonk_program_reporting`] gives.
fn settle_published(
    context: &mut Context,
    published: &mut Published,
    recorded: usize,
) -> Result<Vec<Error>, Error> {
    if !(published.induct_decls.is_empty() && published.struct_decls.is_empty()) {
        context.restore_budget();
        decide_polarities(context, published)?;
        context.restore_budget();
        hold_variances(context, published)?;
    }
    context.restore_budget();
    classify_totality(context, &published.item, false)?;
    context.withhold_unfounded(&published.item);

    context.restore_budget();
    let alone = Definitions {
        items: vec![context.carrying(published.item.clone())].into(),
    };
    // One cache across both: they are seeded from the same recorded entries, so a cache each zonks every distinct recorded type twice.
    let mut zonked = Zonked::default();

    let broken = [
        check_type_totality(context, &alone, recorded, &mut zonked),
        check_proof_totality(context, recorded, &mut zonked),
    ]
    .into_iter()
    .filter_map(Result::err)
    .collect::<Vec<_>>();
    // A refused item vouches for no proof of its own, so what names one is told of it as of any definition.
    if !broken.is_empty() {
        context.restore_budget();
        classify_totality(context, &published.item, true)?;
    }

    Ok(broken)
}

/// What an item's elaboration came to, ahead of its boundary.
enum Reached {
    /// Closed, with the vectors of each definition it declares.
    Closed(Item, Vec<(Global, Vectors)>),
    /// It wrote a goal ([`Context::holds_goals`]) and went no further: the item as it stands.
    ///
    /// **An item is asked once, where its elaboration ends and before anything closes it**: a type once its entries are elaborated, a definition, a recursion and a witness once their levels are settled. Each pass past that place was written for an item with no goal in it: one refuses it, one stops on a former named in it, and the restatement of a recursion rewrites what a report reads.
    ///
    /// **What was written answers, and not the item**, which holds no more of it than elaboration had a use for.
    Holding {
        item: Item,
        /// Each definition's name at the type it is declared by meanwhile, naming no local of the item's. `None` for a family, a record, a concept and a witness, which are read by more than their types, an entry of a registry or of the witness table, so one that holds a goal is taken out, and what reads it is withheld.
        types: Option<Vec<(Global, Term, UniverseContext)>>,
    },
}

/// What one attempt at an item came to.
enum Elaborated {
    /// The item, zonked, as the context now holds it, with the erasure obligations it breaks.
    Published { item: Item, obligations: Vec<Error> },
    /// The item as it elaborated, each goal it wrote, and whether it was published by its types alone or has to be taken out.
    Held {
        item: Item,
        sites: Vec<GoalSite>,
        published: bool,
    },
}

/// The prover's vocabulary, as far as the unit declares it: the names its proofs write or read ([`EntailmentSyntax::targets`](curios_common::EntailmentSyntax::targets)).
fn vocabulary(context: &Context, declarations: &Declarations) -> BTreeSet<Global> {
    let syntax = context.syntax();
    syntax
        .entailment
        .targets(syntax.equality, syntax.conjunction, syntax.eql)
        .map(|name| Global::Authored(name.qualifier()))
        .filter(|name| declarations.declaration(name).is_some())
        .collect()
}

/// Each witness declared among `items`, under the concept and the key its name states ([`WitnessId`](curios_core::WitnessId)), at the place `declarations` gives its name. The lowering read both off how the signature is spelled, over every item of the unit, so a whole compile and a recompile hold one key.
fn declared_witnesses(
    context: &Context,
    items: &[&Item<Lowered>],
    declarations: &Declarations,
) -> Vec<(Global, Declared)> {
    items
        .iter()
        .flat_map(|item| item.definitions())
        .filter(|definition| matches!(definition.kind, DefinitionKind::Witness))
        .map(|definition| {
            let declared = Declared {
                spelled: definition.name.witness_key(),
                module: context.own_island(&definition.name),
                position: declarations
                    .declaration(&definition.name)
                    .expect("a name an item declares is placed"),
            };

            (definition.name, declared)
        })
        .collect()
}

/// What one unit's elaboration produced, before anything is finalized: the module itself and the refusals it recovered from.
struct ElaboratedSuffix {
    /// The items that elaborated, with the registry entries, witness markers and tests of those alone.
    definitions: Definitions,
    /// Every item the unit has in hand, those beside the ones a baseline's walk kept, where a refusal or a goal is to be reported: what a question about the unit is answered from, and what a goal is offered. `None` where neither is, and nothing reads them.
    whole: Option<Definitions>,
    /// A program's entry, stating the type it was judged at, when it elaborated and nothing depends on a refusal.
    entry: Option<Entrypoint>,
    /// Every item's refusal in item order, the entry's after them. Non-empty means the module is not the program that was written, and the caller raises these rather than finalizing it as one.
    refusals: Vec<Error>,
    /// The erasure obligations the kept items break, in item order, the entry's after them: reported, and never a refusal, since what breaks them stands.
    obligations: Vec<Error>,
    /// The declarations that wrote goals, each with the state it elaborated in: reported with the entry's once every item has finished.
    held: Vec<Holding>,
    /// What each declaration asked of the declarations around it: in the attempt that stood, or where the baseline elaborated it for one kept.
    traces: Traces,
    /// Every name of a declaration elaborated again over a baseline: every other the unit declares is kept as the baseline holds it. Empty for a unit compiled whole.
    made: BTreeSet<Global>,
    /// Who asked what, of `traces`, where the unit was compiled over a baseline: the baseline's readers with the edges of what the walk made or dropped replaced.
    readers: Option<Readers>,
}

/// The walk over the declarations of `definitions`, ready to ask for the first: the scope read through, the unit's mounts, concepts and witnesses in `context`, and beside it the prover's vocabulary as far as the unit declares it. What the walk and each of its helpers begin with.
fn begun<'d, 's: 'd>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    over: Option<Over<'d>>,
    (definitions, mounts): (&'d Definitions<Lowered>, &[Mount]),
    declarations: &'d Declarations,
    minted: &Rc<Minted>,
) -> Result<(Demand<'d>, BTreeSet<Global>), Error> {
    // The scope is read through, and nothing of it goes in but each unit's mounts, which a privilege question is answered out of and which the unit's own items may ask while they elaborate. `register_*` rejects a key the scope holds, and the unit declares only its own, so the two cannot collide: a baseline answers for no name before the walk keeps its declaration.
    established.coherent()?;
    context.read_through(established);
    for unit in established.mounts() {
        context.mount(unit);
    }
    // The unit's own mounts, after its scope's. Mount sets are pairwise disjoint, so the order only fixes which entry a lookup finds first among equals, and there are none.
    context.mount(mounts);

    // Elaboration goes on minting in the spaces the unit's lowering minted in, so each counter starts above the lowering's count: a lowered hole and an inserted implicit are distinct metavariables, and an unbound name — a free local the lowering minted — is never an elaborated binder, which would find it bound instead of reporting it. The scope's terms carry neither, so nothing a predecessor minted can meet these.
    context.seed(minted);

    // The prover's vocabulary, as far as the unit declares it: asked for first, each member bringing in what it reads.
    let vocabulary = vocabulary(context, declarations);

    // Every item, because `definitions` carries only its own: the prefix arrived as scope through the replay above rather than as a run of leading items to skip. Each elaborates when it is asked for, after what it reads, which is `demand`'s; over a baseline, the walk holds what the edit could reach, and every other declaration is kept, published from the baseline where it is read or named (`Publisher`).
    //
    // A refused item is reported, undone and poisoned, and the other items are elaborated as if it had never been written; an item that reaches a poisoned name is withheld and reports nothing of its own. What is undone, what is left and why a dependent is silent is `recovery`'s.
    let mut demand = Demand::new(
        definitions,
        declarations,
        Poison::seeded(context.take_broken()),
        Survivors::default(),
        over,
    )
    .beside(context.helping());
    demand.reach(context, &vocabulary);
    let held_items = demand.held_items().collect::<Vec<_>>();

    // The concepts the declarations the walk holds declare, each registered under its name with the superclass edges its lowering read off its fields, which hold no term, and the witness markers alongside — witness *table* entries register per item (`elaborate_module_let`), once the elaborated head exists. A family's entry and a record's are registered where their item closes over its members, whole (`elaborate_module_nominal`), and every other declaration's where it is published (`Context::publish_kept`).
    for (name, nominal) in held_items.iter().flat_map(|item| item.nominals()) {
        if let Some(concept) = nominal.concept() {
            context.register_concept(name, concept.clone())?;
        }
    }
    for item in &held_items {
        for (name, declared) in item.declared() {
            if declared == curios_core::Declared::Witness {
                context.mark_witness_declaration(&name);
            }
        }
    }
    check_concept_registry(context)?;

    // Where each name of the unit is written, and which of them the walk holds: what an item reads of a declaration that has not elaborated is then a need, never an absence. Every witness among them goes in under the key its name states, which is what a question about its concept is answered by until it elaborates.
    for (name, declared) in declared_witnesses(context, &held_items, declarations) {
        context.declare_witness(name, declared);
    }
    context.begin_unit(declarations.clone(), demand.held_names());

    Ok((demand, vocabulary))
}

/// Finish declarations of a unit ahead of the walk that `ahead` is shared with, until it closes the shelf: what a helper does, on a thread and in a `context` of its own, over the scope and the lowering that walk is handed, each its own copy. A unit whose walk cannot begin is the walk's to refuse.
pub fn elaborate_ahead<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    definitions: &Definitions<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
    ahead: &Ahead,
) {
    profile!("elaborate_ahead");
    let declarations = Declarations::of(definitions);
    if let Ok((mut demand, vocabulary)) = begun(
        context,
        established,
        None,
        (definitions, mounts),
        &declarations,
        minted,
    ) {
        demand.help(context, &vocabulary, ahead);
    }
}

/// Elaborate a unit's [`Definitions`] against an already-elaborated scope, returning what it added. Each top-level item is checked and defined *cumulatively among the declarations*, which no frame holds, so every definition stays in scope for later items, the entrypoint's body and the type it states. Returns the rebuilt suffix, its entry stating the type its body was judged at, reduced through the accumulated definitions.
///
/// Elaboration is authoritative: the returned module — not the lowered input — is what `erase` reads, each item zonked where it was published ([`zonk_published`]).
///
/// **One protocol serves both entry points**, and that is the point. `established` is [`Established::nothing`] for a from-scratch elaboration and the units in scope otherwise; every step below degenerates to the whole-module reading when it is empty, so there is no second implementation to keep in agreement by reading — the shape of a configuration-dependent defect, a rule correct in the configuration its author was looking at and wrong in the other one.
///
/// A scope is read through and nothing of it is elaborated ([`Context::read_through`]): a declaration of it is consed in the table the unit publishes through as it is first read ([`Established::published`]). Nor is a declaration a unit compiled `over` a baseline keeps: `established` holds the baseline as its last layer ([`Established::keeping`]), answering for every declaration the walk does not hold, and for each it holds from where the walk keeps it. `declarations` are the ones `definitions`' items make, by which the walk asks for one.
fn elaborate_definitions_suffix<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    over: Option<Over<'_>>,
    (definitions, mounts): (&Definitions<Lowered>, &[Mount]),
    declarations: &Declarations,
    minted: &Rc<Minted>,
    tail: Option<Tail<'_>>,
) -> Result<ElaboratedSuffix, Error> {
    profile!("elaborate_definitions_suffix");
    let entry_stamp = ItemStamp(definitions.items.len());
    let (mut demand, vocabulary) = begun(
        context,
        established,
        over,
        (definitions, mounts),
        declarations,
        minted,
    )?;
    {
        profile!("demand::all");
        demand.all(context, &vocabulary);
    }
    demand.note_abroad(established);
    let made = demand.made_names();
    let publisher = demand.publisher();
    let Walk {
        poison,
        mut survivors,
        traces,
        readers,
        recursions,
    } = demand.into_parts();

    context.set_island(Qualifier::empty());
    // A test program's tail is synthesized here rather than handed in: it lists the tests no refusal poisoned, known once the items have elaborated, since a test of a refused declaration is that refusal's dependent and is no longer in the module to schedule. The filter asks the poison rather than the survivors because a unit's tests are scheduled into the tail of the program compiled after it, whose own module declares none of them, so a filter over this module's survivors would drop every one. The unit's own written entry — the ordinary program — is not part of a test program and is neither checked nor kept.
    let synthesized;
    let entry = match tail {
        None => None,
        Some(Tail::Entry(entry)) => Some(entry),
        Some(Tail::Tests { runner, scheduled }) => {
            let scheduled = scheduled
                .iter()
                .filter(|test| !poison.holds(test))
                .cloned()
                .collect::<Vec<_>>();
            synthesized = test_program_tail(context, runner, &scheduled);
            Some(&synthesized)
        }
    };

    // The entry is checked as an item is — under its own stamp, undone when refused, withheld when it reaches a poisoned name — except that nothing depends on it, so its refusal poisons nothing. The type it states is part of it: an annotation naming a refused declaration makes the entry that declaration's dependent.
    let withheld = entry.is_some_and(|entry| poison.reaches_entry(entry));
    // Elaborated, drained of what it parked, reduced to the type it states and settled, as one attempt: a refusal at any of the four undoes what the entry recorded, and a withheld entry is attempted as none is.
    let attempted = |context: &mut Context, entry: Option<&Entrypoint<Lowered>>| {
        let elaborated = elaborate_entry(context, entry)?;
        context.drain_parked()?;
        let entry = match elaborated {
            Some(Entrypoint { body, type_ }) => {
                // The type the entry states from here on is its judged type reduced through the unit's definitions, the spelling every later stage reads it in.
                let type_ = type_.expect("elaboration states the type the entry was judged at");
                let type_ = reduce_with(context, &type_)?;
                Some(Entrypoint {
                    body,
                    type_: Some(type_),
                })
            }
            None => None,
        };
        settle_entry(context, entry)
    };
    // What the entry names is published ahead of its first attempt where it was kept, as what a declaration's lowered form names is, since each read unpublished would void an attempt. What it reads through a body, a signature or a witness is met as it is read.
    if let Some(entry) = entry.filter(|_| !withheld) {
        publisher.publish_needed(context, entry.reaches());
    }
    let (entry, entry_obligations) = loop {
        let mark = ItemMark::begin(context);
        context.attempt(&[]);
        // The entry is not an item, so each attempt at it gets its own budget on the same footing as one.
        context.restore_budget();
        let opened = entry
            .filter(|_| !withheld)
            .map(|entry| context.open_entry(entry));
        // A refusal that stands is settled for its reader before the needs are taken, so what its report read of a kept declaration voids the attempt as what the entry read does.
        let elaborated = match attempted(context, opened.as_ref()) {
            Err(error) if context.needs_nothing() => Err(error.settled(context)),
            elaborated => elaborated,
        };
        // The binder lints of an entry read whole, decided before its needs are taken, as a declaration's are: one refused, withheld or holding a goal is told of no binder.
        let lints = match &elaborated {
            Ok(settled) if settled.whole && context.needs_nothing() => context.entry_lints(),
            _ => Vec::new(),
        };
        // Every item has finished, so what the entry read and found missing was a declaration kept and not yet published: published, and the entry attempted again, as a declaration's attempt is.
        let needs = context.take_needs();
        if !needs.is_empty() {
            sample!(DEMAND_VOID, needs.len());
            mark.void(context, definitions, &[]);
            assert!(
                publisher.publish_needed(context, needs.into_keys()),
                "the entry read a declaration no item finished and the walk did not keep"
            );
            continue;
        }
        break match elaborated {
            Ok(settled) => {
                context.hold_entry_lints(lints);
                (settled.entry, settled.obligations)
            }
            Err(error) => {
                mark.undo(context, &[]);
                survivors.refuse(entry_stamp, error);
                (None, Vec::new())
            }
        };
    };
    // What reads a declaration that holds a goal read a name bound to nothing: its obligations are judged once the goal is filled, the entry's as a declaration's.
    let entry_obligations =
        match survivors.held() {
            [] => entry_obligations,
            held => {
                let read;
                let readers = match &readers {
                    Some(readers) => readers,
                    None => {
                        read = Readers::of(&traces);
                        &read
                    }
                };
                let waiting = awaiting_goals(&recursions, readers, held);
                let places = waiting
                    .iter()
                    .filter_map(|name| recursions.owner(name))
                    .collect();
                survivors.hold_back(&places);
                let asked = context.take_trace();
                let reads_one = asked.asked().iter().any(|(question, answered)| {
                question.subject().is_some_and(|name| waiting.contains(name))
                    || matches!(answered, Answered::Witness(Some(found)) if waiting.contains(found))
            });
                match reads_one {
                    true => Vec::new(),
                    false => entry_obligations,
                }
            }
        };

    // The output carries the *rebuilt* registry entries (pulled back from the context, where the per-group rebuild re-registered them), so `erase` sees elaborated telescopes, zonked where their declarations were published. An entry the context no longer holds was a refused or withheld item's, taken out with it: the module carries the survivors' entries and no other, since an entry whose declaring item is absent would reach the certifier and erasure in its lowered form, which nothing zonked.
    let Survived {
        items,
        refusals,
        mut obligations,
        held,
    } = survivors.into_parts();
    obligations.extend(entry_obligations);

    // Each former leaves with the entry the context rebuilt for it: elaborated telescopes, zonked, with the vectors its settling wrote.
    let items = items
        .into_iter()
        .map(|item| context.carrying(item))
        .collect::<Vec<_>>();
    let definitions = Definitions {
        items: items.into(),
    };

    // A goal is offered each name its unit declares, so one the walk kept is published where a goal is to be reported, whether or not anything read it.
    let goals = !held.is_empty() || (entry.is_some() && context.holds_goals());
    let whole = (goals || !refusals.is_empty()).then(|| {
        let kept = match over {
            Some(over) => over.kept(&made).cloned().collect::<Vec<_>>(),
            None => Vec::new(),
        };
        if goals {
            publisher.publish_needed(context, kept.iter().flat_map(Item::declared_names));
        }
        let items = definitions
            .items
            .iter()
            .cloned()
            .chain(kept)
            .collect::<Vec<_>>();

        Definitions {
            items: items.into(),
        }
    });

    Ok(ElaboratedSuffix {
        definitions,
        whole,
        entry,
        refusals,
        obligations,
        held,
        traces,
        made,
        readers,
    })
}

/// Every name of a declaration whose obligations wait for a goal to be filled: each declaration that holds one, and each that asked anything of one that waits, as `readers` holds who asked what, a recursion waiting whole.
fn awaiting_goals(
    recursions: &Recursions<'_>,
    readers: &Readers,
    held: &[Holding],
) -> BTreeSet<Global> {
    let mut waiting = BTreeSet::new();
    let mut reached = held
        .iter()
        .flat_map(|holding| holding.item.declared_names())
        .collect::<Vec<_>>();
    while let Some(name) = reached.pop() {
        // One that is no declaration of the unit's reads nothing of it.
        let names = recursions
            .owner(&name)
            .map(|declaration| recursions.names(declaration));
        for name in names.into_iter().flatten() {
            if waiting.insert(name) {
                reached.extend(readers.of_name(&name).iter().map(|(reader, _)| *reader));
            }
        }
    }

    waiting
}

/// Elaborate the entry at the type it states — first the type, then the body against it — or, where it states none, infer the body's; either way the rebuilt entry states the type its body was judged at.
///
/// A stated type is a written type like any item's, and elaborating it is what makes it usable as an expectation: a universe-polymorphic head arrives instantiated, and an application of a type former reduces to the intrinsic it denotes. Left raw it would stay exactly as lowered, so `List(Nat)` would reach conversion as an `Apply` no unfolding could reconcile with the inferred `Intrinsic::ListType` — a mismatch reported between two spellings of the same type. Elaborating here rather than in the caller keeps it in the frame every item was just defined into, which is the scope its globals resolve against.
///
/// The rebuilt entry carries the type it was judged at whether it was stated or inferred, because every stage after this one reads it there: the certifier rechecks the body against it, `zonk` walks it, and erasure seals the entry at it. Keeping only a written annotation would leave the program contract a compile supplies nowhere in the module, so the certifier would infer the body's type rather than check it, and erasure would take the type from a second channel.
fn elaborate_entry(
    context: &mut Context,
    entry: Option<&Entrypoint<Lowered>>,
) -> Result<Option<Entrypoint>, Error> {
    // A unit with no entrypoint has none to elaborate and no type for one — the `Entrypoint` carries both, which is what keeps them one fact from here to the certifier.
    let Some(entry) = entry else {
        return Ok(None);
    };
    context.enter_entry();
    let mode = match &entry.type_ {
        Some(stated) => Mode::Check(Expectation::own(check_is_sort(context, stated)?.0)),
        None => Mode::Infer,
    };
    let (body, type_) = elaborate(context, &entry.body, mode)?;

    Ok(Some(Entrypoint {
        body,
        type_: Some(type_),
    }))
}

/// An entry as [`settle_entry`] leaves it.
struct SettledEntry {
    entry: Option<Entrypoint>,
    /// The erasure obligations the entry breaks.
    obligations: Vec<Error>,
    /// Whether there is an entry and it wrote no goal: one read whole, which alone is told of its binders.
    whole: bool,
}

/// Settle an elaborated entry: its universes defaulted, and, where it wrote no goal, the entry zonked and its two erasure obligations decided, reported and not raised. Asked inside the entry's attempt, so what any of it reads of a declaration kept and not yet published voids the attempt as what the entry's elaboration read does.
///
/// The order is load-bearing, in two places:
///
/// - `default_universes` then [`zonk_entry`] come first, which is what makes the entry metavariable-free by construction: it errors on an unsolved hole, so no metavariable can later be solved to a partial term.
/// - [`Context::restore_budget`] precedes the obligations because they reduce, and they have to spend on the same footing as an item's rather than on whatever the entry's check left.
///
/// **An entry that wrote a goal is settled no further**: it is reported with the unit's goals once the walk is done ([`finalize_and_check`]), and a strict zonk would report a goal as a hole nothing solved. A goal another declaration wrote stops nothing here, as it stops no item: the entry is zonked, and a refusal of it is told beside the goals.
///
/// The obligations are the entry's alone: every item's were decided as it was published, and took the terms it recorded, so what is left recorded is the entry's. Reported rather than raised, since `curios-cert` decides them independently, and a fixture this checker refuses must still be able to reach it: a short circuit here would return no module at all, leaving "would the certifier have caught it?" unobservable, which is exactly the quadrant the trusted base most needs to see. The public entry points raise the first verdict, so nothing on the compile path is weakened.
fn settle_entry(context: &mut Context, entry: Option<Entrypoint>) -> Result<SettledEntry, Error> {
    let mut entry_terms = Vec::new();
    if let Some(entry) = &entry {
        entry_terms.push(entry.body.clone());
        entry_terms.extend(entry.type_.clone());
    }
    let mut entry_terms = context
        .default_universes(&entry_terms.iter().collect::<Vec<_>>())?
        .into_iter();
    let entry = entry.map(|entry| Entrypoint {
        body: entry_terms.next().expect("entry body was finalized"),
        type_: entry
            .type_
            .map(|_| entry_terms.next().expect("entry type was finalized")),
    });
    let whole = entry.is_some() && !context.holds_goals();
    if !(whole || entry.is_none()) {
        return Ok(SettledEntry {
            entry,
            obligations: Vec::new(),
            whole,
        });
    }

    let entry = entry.map(|entry| zonk_entry(context, &entry)).transpose()?;
    context.restore_budget();
    let mut zonked = Zonked::default();
    let obligations = check_proof_totality(context, 0, &mut zonked)
        .err()
        .map(|error| error.settled(context))
        .into_iter()
        .collect();

    Ok(SettledEntry {
        entry,
        obligations,
        whole,
    })
}

/// What finalizing an elaborated unit decided: the module, the entry a program closes with — stating the type it was judged at — and the erasure obligations this checker decides but does not always raise; see [`elaborate_and_zonk_program_reporting`] for why they are reported rather than thrown.
struct Finalized {
    definitions: Definitions,
    entry: Option<Entrypoint>,
    /// Type totality and proof totality, reported rather than raised. Empty when the module and its entry carry none.
    obligations: Vec<Error>,
    /// The order the module's items were put in ([`Definitions::in_order`]).
    order: Order,
}

/// A program elaborated, zonked and checked, with the erasure obligations elaboration decided over it reported rather than raised — see [`elaborate_and_zonk_program_reporting`].
pub struct FinalizedProgram {
    pub definitions: Definitions,
    /// The entry the program closes with, stating the type it was judged at. `None` only where it was withheld for reaching an item the lowering could not read — see [`elaborate_and_zonk_program`].
    pub entry: Option<Entrypoint>,
    /// Type totality and proof totality, reported rather than raised. Empty when the program carries none.
    pub obligations: Vec<Error>,
}

/// Finalize an elaborated module, and a program's entry beside it: report the goals the unit wrote, hold the module's universes to their schemes, put it in the order it is stored in, and hold the entry's universes to the module's schemes.
///
/// Every check of a declaration the consistency claim rests on was applied as the declaration was published ([`settle_published`]), and the entry was settled inside its own attempt ([`settle_entry`]); every entry point that produces an elaborated module comes through there and through here. What is left for this function is what belongs to no attempt: the goals, reported once every declaration has finished, and what reads the module whole.
///
/// **No item is zonked here, or searched for a goal.** An item is published zonked, strictly, with the registry entries it declares ([`zonk_published`]), and a declaration that wrote a goal is held out of the module, so a second pass over the items would find what the first left: nothing.
///
/// `obligations` are the ones the items broke, in item order, the entry's after them.
fn finalize_and_check(
    context: &mut Context,
    definitions: Definitions,
    whole: Option<Definitions>,
    entry: Option<Entrypoint>,
    held: Vec<Holding>,
    obligations: Vec<Error>,
) -> Result<Finalized, Error> {
    profile!("finalize_and_check");
    // Written goals report as one complete batch: the items', each found as its item finished (`held`), then the entry's, whose state is the context's own, so a goal-bearing program fails with every goal located rather than with the first. A goal of the entry's is written in no declaration, and an entry refused has none told.
    let sites = match &entry {
        Some(_) => context.goals(),
        None => Vec::new(),
    }
    .into_iter()
    .map(|id| (id, None))
    .collect::<Vec<_>>();
    if !(held.is_empty() && sites.is_empty()) {
        let goals = Error::goals(report_written_goals(
            context,
            &whole.expect("a walk that met a goal hands on every item in hand"),
            entry.as_ref(),
            held,
            &sites,
        ));

        return Err(Error::batch(
            obligations.into_iter().chain([goals]).collect(),
        ));
    }

    validate_universes(&definitions);
    // The order the unit is stored in, given once: every walk after this one takes the items as they come.
    let (definitions, order) = definitions.in_order();
    if let Some(entry) = &entry {
        validate_entry_universes(&definitions, entry);
    }

    Ok(Finalized {
        definitions,
        entry,
        obligations,
        order,
    })
}

/// Report every goal a unit wrote, the items' in item order and the entry's (`sites`) after them, each with what fits it drawn from the unit as it was written.
///
/// A declaration that wrote a goal is not among `definitions`' items, which are the ones that finished. It is put back among them here, once every declaration of the unit has finished, so a goal is offered the definitions written beside its own whichever of them elaborated first. Each declaration's goals are reported in the state it elaborated in ([`Context::within`]) and where it is written ([`Context::standing_at`]), and the entry's in the context's own.
fn report_written_goals(
    context: &mut Context,
    definitions: &Definitions,
    entry: Option<&Entrypoint>,
    held: Vec<Holding>,
    sites: &[GoalSite],
) -> Vec<GoalReport> {
    /// Where `item` is written among the unit's items, a recursion where its first member is.
    fn place(context: &Context, item: &Item) -> Option<usize> {
        item.declared_names()
            .iter()
            .filter_map(|name| context.written_at(name))
            .min()
    }

    let mut written = definitions.items.to_vec();
    written.extend(held.iter().map(|holding| holding.item.clone()));
    written.sort_by_key(|item| place(context, item));

    let mut reports = Vec::<(_, Vec<_>)>::new();
    for Holding { state, item, sites } in held {
        context.within(state, |context| {
            let reported = sites
                .iter()
                .flat_map(|site| {
                    context.standing_at(site.1, |context| {
                        report_goals(context, std::slice::from_ref(site), &written, entry)
                    })
                })
                .collect();
            reports.push((place(context, &item), reported));
        });
    }
    reports.sort_by_key(|(place, _)| *place);
    let mut reports = reports
        .into_iter()
        .flat_map(|(_, reports)| reports)
        .collect::<Vec<_>>();
    reports.extend(report_goals(context, sites, &written, entry));

    reports
}

/// The erasure-obligation verdicts, as one error — how every caller but the path that reports them beside the certifier's verdicts consumes [`finalize_and_check`]'s report. Both obligations are reported when both fail: they are decided independently, and a reader fixing one is owed the other.
fn raise(outcome: Finalized) -> Result<(Definitions, Option<Entrypoint>), Error> {
    let Finalized {
        definitions,
        entry,
        obligations,
        ..
    } = outcome;
    match obligations.is_empty() {
        true => Ok((definitions, entry)),
        false => Err(Error::batch(obligations)),
    }
}

/// What a run with refusals raises: every refusal in item order, then what finalizing the survivors said — the erasure obligations they break, with their goal batch where they wrote goals, or a universe its scheme does not admit. The survivors are finalized anyway so that the goals beside the refusals are reported in the same run.
fn refused(refusals: Vec<Error>, finalized: Result<Finalized, Error>) -> Error {
    let mut errors = refusals;
    match finalized {
        Ok(finalized) => errors.extend(finalized.obligations),
        Err(error) => errors.push(error),
    }

    Error::batch(errors)
}

/// Which final term a program's elaboration checks: the entry it closes with, or a test program's tail synthesized over the unit's registered tests once its items are defined. A policy rather than an entry handed in, because the tail cannot be built before the items it schedules have elaborated and must not be built anywhere else.
#[derive(Debug, Clone, Copy)]
pub enum Tail<'a> {
    /// The program's own [`Entrypoint`], exactly as lowered.
    Entry(&'a Entrypoint<Lowered>),
    /// A test program's: `runner`'s body applied to the list of the `scheduled` tests, judged at the type `runner` states, replacing the program's written entry; a unit with no tests gets it over the empty list.
    Tests {
        runner: &'a Entrypoint<Lowered>,
        scheduled: &'a [Global],
    },
}

/// Elaborate one unit's [`Definitions`] against the units already established, then zonk and check it.
///
/// `established` is that scope: the modules elaborated ahead of this one, in dependency order and *borrowed* rather than merged. What a predecessor contributes is read through it as it is asked for — a name's type and body and a registry entry consed in the unit's table, a totality verdict and the witness at a key as they stand — and nothing of it is seeded into the [`Context`] but its mounts.
///
/// Sound because a scope is unit-independent: its items never see this unit's code, and — since top-level definitions are excluded from a metavariable's Γ (`Context::identity_snapshot`) — an item elaborates against the identical local context it would with no scope at all, so the solutions (and the zonked output) are identical.
///
/// **The returned module holds this unit's items and no one else's.** That is a contract rather than an artifact of how the elaboration happens to be written: `curios_erase::erase_unit` erases a unit *onto* what its scope already erased, and re-deriving the standard library on every compilation is exactly what carrying it here would cost.
///
/// Beside it comes what each of its declarations asked of the declarations around it ([`Traces`]), which a later compile of the unit keeps a declaration by.
///
/// **Over a baseline** (`recompile`), the walk visits what the edit could reach: a declaration is kept as the baseline holds it where nothing it asked moved, published from it where it is read or named (`Publisher`), and every other is elaborated, each deciding its own vectors, totality and erasure obligations as it is published and reading a kept declaration's as the baseline left them. What the walk made of the baseline comes back beside the unit ([`Recompiled`]). Over none, every declaration is elaborated.
pub fn elaborate_and_zonk_unit<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    recompile: Option<Recompile<'_>>,
    definitions: &Definitions<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
) -> Result<ElaboratedUnit, Error> {
    let FinishedUnit {
        finalized,
        traces,
        recompiled,
    } = elaborate_and_zonk(
        context,
        established,
        recompile,
        (definitions, mounts),
        minted,
        None,
    )?;
    raise(finalized).map(|(definitions, _)| ElaboratedUnit {
        definitions,
        traces,
        recompiled,
    })
}

/// [`elaborate_and_zonk_unit`] for a program: `definitions` and the term `tail` closes it with, both elaborated, zonked and checked.
///
/// The entry comes back `None` only where it was withheld for reaching an item the lowering could not read. Withholding records no refusal — that is `recovery`'s decision for every dependent of a broken item — so the caller, which holds the broken items, reports them, and a program with none always has its entry.
pub fn elaborate_and_zonk_program<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    definitions: &Definitions<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
    tail: Tail<'_>,
) -> Result<(Definitions, Option<Entrypoint>), Error> {
    elaborate_and_zonk_entry(
        context,
        established,
        None,
        definitions,
        mounts,
        minted,
        tail,
    )
    .map(|(elaborated, entry)| (elaborated.definitions, entry))
}

/// [`elaborate_and_zonk_program`] with what each declaration of `definitions` asked beside it: what a program's declarations are compiled by where they are a unit, kept and compiled over like any other, and the term that closes the program is elaborated in their walk.
///
/// One walk and not two, so what is reported of a program holding a refused declaration is every refusal and what the entry said beside them, as it is of a program compiled whole.
///
/// Over a baseline (`recompile`) the walk is [`elaborate_and_zonk_unit`]'s over one, with the entry elaborated at its end, as it is where nothing is kept.
pub fn elaborate_and_zonk_entry<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    recompile: Option<Recompile<'_>>,
    definitions: &Definitions<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
    tail: Tail<'_>,
) -> Result<(ElaboratedUnit, Option<Entrypoint>), Error> {
    let FinishedUnit {
        finalized,
        traces,
        recompiled,
    } = elaborate_and_zonk(
        context,
        established,
        recompile,
        (definitions, mounts),
        minted,
        Some(tail),
    )?;
    raise(finalized).map(|(definitions, entry)| {
        (
            ElaboratedUnit {
                definitions,
                traces,
                recompiled,
            },
            entry,
        )
    })
}

/// [`elaborate_and_zonk_program`] with the erasure obligations *reported* rather than raised.
///
/// Elaboration is no less checked: everything that decides whether the program is well-typed still short-circuits. What is handed back instead of thrown is the pair of obligations `curios-cert` also decides — type totality and proof totality — and the reason is that a fixture this checker refuses must still be able to reach the certifier. Raising leaves no program, so whether the certifier would have refused the same program is unobservable, and that is precisely the disagreement worth seeing: an obligation only this side enforces is the trusted base resting on an elaborator-only analysis. The two-checker fixture harness in `curios` is the caller; every other caller wants [`elaborate_and_zonk_program`].
pub fn elaborate_and_zonk_program_reporting<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    definitions: &Definitions<Lowered>,
    mounts: &[Mount],
    minted: &Rc<Minted>,
    tail: Tail<'_>,
) -> Result<FinalizedProgram, Error> {
    let FinishedUnit {
        finalized:
            Finalized {
                definitions,
                entry,
                obligations,
                ..
            },
        ..
    } = elaborate_and_zonk(
        context,
        established,
        None,
        (definitions, mounts),
        minted,
        Some(tail),
    )?;

    Ok(FinalizedProgram {
        definitions,
        entry,
        obligations,
    })
}

/// The span the walk every unit and program is elaborated by opens.
pub const ELABORATE_AND_ZONK: &str = "elaborate_and_zonk";

/// The walk every unit and program is elaborated by: the items, then the term `tail` closes a program with, finalized together, with what each declaration asked beside them. Over a baseline (`recompile`) the walk visits what the edit could reach, and what it finalizes is the declarations it elaborated and the ones it kept, as one module.
fn elaborate_and_zonk<'s>(
    context: &mut Context<'s>,
    established: &'s Established<'_>,
    recompile: Option<Recompile<'_>>,
    (definitions, mounts): (&Definitions<Lowered>, &[Mount]),
    minted: &Rc<Minted>,
    tail: Option<Tail<'_>>,
) -> Result<FinishedUnit, Error> {
    profile!(ELABORATE_AND_ZONK);
    grown(|| {
        let whole;
        let (declarations, over) = match &recompile {
            Some(recompile) => (
                recompile.declarations,
                Some(Over {
                    baseline: recompile.baseline,
                    places: recompile.places,
                    traces: recompile.traces,
                    minted: recompile.minted,
                    relowered: recompile.relowered,
                    dropped: recompile.dropped,
                    readers: recompile.readers,
                    established,
                    candidates: recompile.candidates,
                }),
            ),
            None => {
                whole = Declarations::of(definitions);
                (&whole, None)
            }
        };
        let elaborated = elaborate_definitions_suffix(
            context,
            established,
            over,
            (definitions, mounts),
            declarations,
            minted,
            tail,
        )?;
        // Taken before finalizing consumes them: where the walk refused, the declarations that elaborated are what a question about the unit answers them from, with the ones the baseline holds that this walk kept — every one it did not hold, refused or withheld among those it held, and the new text's lowering did not drop.
        if !elaborated.refusals.is_empty() {
            let whole = elaborated
                .whole
                .clone()
                .expect("a walk that refused hands on every item in hand");
            context.hold_elaborated(whole, elaborated.traces.clone());
        }
        let finalized = finalize_and_check(
            context,
            elaborated.definitions,
            elaborated.whole,
            elaborated.entry,
            elaborated.held,
            elaborated.obligations,
        );
        // Every record the walk holds, a kept declaration's the baseline made among them, whatever the walk concluded: what a refusal is reported with, and what a unit is made with.
        context.hold_lints(&elaborated.traces);
        if !elaborated.refusals.is_empty() {
            return Err(refused(elaborated.refusals, finalized));
        }
        // Nothing of the scope is merged back in. The unit's items, the unit's declarations: what a predecessor contributes is scope, and every consumer past this point takes it as such — `Globals` at the certifier, a view at erasure.
        let finalized = finalized?;
        let mut traces = elaborated.traces;
        let Some(recompile) = recompile else {
            traces.ordered(finalized.order.clone());

            return Ok(FinishedUnit {
                finalized,
                traces,
                recompiled: None,
            });
        };

        let Finalized {
            definitions: made,
            entry,
            obligations,
            ..
        } = finalized;
        let Assembled {
            definitions,
            places,
            order,
        } = {
            profile!("assemble_unit_over");
            recompile.assembled(&elaborated.made, made)
        };
        traces.ordered(order.clone());

        // What was finalized holds the declarations elaborated now, so the entry's universes were held to their schemes alone: here to every declaration's, the kept ones' with them.
        if let Some(entry) = &entry {
            validate_entry_universes(&definitions, entry);
        }

        Ok(FinishedUnit {
            finalized: Finalized {
                definitions,
                entry,
                obligations,
                order,
            },
            traces,
            recompiled: Some(Recompiled {
                places,
                readers: elaborated
                    .readers
                    .expect("a walk over a baseline keeps who asked what"),
                made: elaborated.made,
            }),
        })
    })
}

/// What the walk hands back: what it finalized, its obligations still to raise or report, what each declaration asked, and what a walk over a baseline made of it.
struct FinishedUnit {
    finalized: Finalized,
    traces: Traces,
    recompiled: Option<Recompiled>,
}

/// What a unit compiled over a baseline hands elaboration: the baseline, as an earlier text of the unit elaborated, with the places of its names; what each of its declarations asked as it elaborated, and who asked what of those traces; and what the new text's lowering made of it: the declarations its items make, the names it lowered anew, and the names it no longer declares.
///
/// The scope elaboration is handed holds the baseline as its last layer ([`Established::keeping`]), which is the caller's to arrange, as it is that the baseline was compiled after the units this one is.
pub struct Recompile<'a> {
    pub baseline: &'a Definitions,
    pub places: &'a Places,
    pub traces: &'a Traces,
    pub readers: &'a Readers,
    /// What the baseline's lowering recorded of each of its declarations.
    pub minted: &'a Minted,
    /// The declarations the new text's lowered items make.
    pub declarations: &'a Declarations,
    /// The names whose lowered item is not the baseline's own: new to the unit, or lowered again.
    pub relowered: &'a BTreeSet<Global>,
    /// The names the baseline declares and the new text's lowering does not.
    pub dropped: &'a BTreeSet<Global>,
    /// What a cabinet holds of declarations elaborated before, where a declaration to be made may be taken from one of its records (`curios_elab::Candidating`).
    pub candidates: Option<&'a dyn Candidates>,
}

/// A unit elaborated: its module and what each of its declarations asked, with what a walk over a baseline made of it beside them.
pub struct ElaboratedUnit {
    pub definitions: Definitions,
    pub traces: Traces,
    /// What the walk made of the unit's baseline: `None` for a unit compiled whole.
    pub recompiled: Option<Recompiled>,
}

/// What a walk over a baseline hands on beside the unit it elaborated: where its module holds each name, who asked what of its traces, and every name of a declaration elaborated again.
pub struct Recompiled {
    /// Where the unit's module holds each name, where its baseline's places were handed on with the names of what the walk changed placed again: `None` where they are made the first time something asks.
    pub places: Option<Places>,
    pub readers: Readers,
    /// Every name of a declaration elaborated again: every other the unit declares is kept as the baseline holds it.
    pub made: BTreeSet<Global>,
}

/// What [`Recompile::assembled`] makes of a recompile's declarations: the module, in the order a module is stored in, where it holds each name, where that was handed on, and the order.
struct Assembled {
    definitions: Definitions,
    places: Option<Places>,
    order: Order,
}

impl Recompile<'_> {
    /// The declarations elaborated and the ones kept as one module, in the order a module is stored in: `made`, the items of the declarations named in `made_names`, with the baseline's own item and registry entries for every other declaration of the lowered module, and no item of a name the recompile dropped. The order is the baseline's revised by what was made, every item it does not move standing where the baseline holds it ([`Order::revised`]); where no revision resolves it, the module is put in order whole.
    fn assembled(&self, made_names: &BTreeSet<Global>, made: Definitions) -> Assembled {
        let made = made.items.into_iter().collect::<Vec<_>>();
        let definitions = |items| Definitions { items };
        if let Some(Revised {
            items,
            places,
            order,
        }) = self
            .traces
            .order()
            .revised(self.baseline, self.places, &made, self.dropped)
        {
            return Assembled {
                definitions: definitions(items),
                places,
                order,
            };
        }

        profile!("assembled");
        let mut items = Items::from(made);
        items.extend(
            self.baseline
                .items
                .iter()
                .filter(|item| {
                    item.declared_names().first().is_some_and(|name| {
                        !made_names.contains(name) && !self.dropped.contains(name)
                    })
                })
                .cloned(),
        );
        let (definitions, order) = definitions(items).in_order();

        Assembled {
            definitions,
            places: None,
            order,
        }
    }
}
