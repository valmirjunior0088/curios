//! The elaborator's driver for the shared variance analysis: when it runs, and where its vectors live.
//!
//! The analysis itself lives in `curios-analysis/src/variance.rs` (see that module for the rule and its rationale) and is run by both checkers. It runs here once for each declaration, as a family's group finalizes, because a later item of the same declaration may compare two of its instances: that vector is kept on the context's registry entry, and it is the one the unit carries. The certifier computes its own over the finished declaration, and refuses an entry that carries an irrelevance past it.
//!
//! The same walk reads a definition, once, where its levels have closed ([`definition_vectors`]): which of them its value holds. A definition whose value is a struct or tuple literal is read a field at a time as well ([`field_variances`]), since a projection of it is that field's value, and one whose value is a field of one of its binders is marked so ([`parameter_field`]), since applied in full it is that field of its argument. Those vectors are the elaborator's alone, since the certifier decides two instances of a definition by unfolding them, so nothing holds them to a second reading.

use {
    crate::{
        Constructed, Context, Error, Opened, Vectors, is_proof_in, reduce_with,
        zonk_solved_term_metas,
    },
    curios_analysis::{
        Analyzed, VarianceVectors, answers_a_type, held_by, held_levels, variance_vectors,
    },
    curios_common::Plicity,
    curios_core::{
        Bound, Build, Entry, Families, Func, FuncType, Global, InductDecl, Level, LevelHead,
        ParameterField, Proj, RecGroup, Struct, StructDecl, Subterm, Term, Totality, Tuple,
        UniverseContext, UniverseMetaId, UniverseParam, Variance, rewrite_universe_levels,
        universe_params,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet},
        slice,
    },
};

/// The registries as conversion's level alignment reads them: a family's vector is the one its entry holds while the unit elaborates, empty for a family still inside its own group, so every level of it is compared there, a definition's is the one it finished with, and a constructor's, which unfolds to a value of its family, is the family's. Two sorts are handed back beside the levels, so a caller reads those too: two sides whose levels agree may be apart in a sort alone.
impl Families for Context<'_> {
    fn induct(&self, name: &Global) -> Option<&InductDecl> {
        self.induct_decl(name)
    }

    fn struct_(&self, name: &Global) -> Option<&StructDecl> {
        self.struct_decl(name)
    }

    fn definition(&self, name: &Global) -> Option<(&[Variance], usize)> {
        self.definition_variances(name).or_else(|| {
            let Constructed {
                declaration, tag, ..
            } = self.constructed(name)?;
            let payload = declaration.payload_plicities(&tag)?;

            Some((
                declaration.variances(),
                declaration.param_count() + payload.len(),
            ))
        })
    }

    fn field(&self, name: &Global, slot: usize) -> Option<(&[Variance], usize)> {
        self.field_variances(name, slot)
    }

    fn parameter_field(&self, name: &Global) -> Option<(ParameterField, usize)> {
        Context::parameter_field(self, name)
    }

    fn pairs_sorts(&self) -> bool {
        true
    }
}

/// The registries as the structural arms read them, where no type is at hand for eta to apply two curried heads at: the families' vectors, no definition's, and a head short of its full application compared level by level, which is the certifier's rule for two instances that reduction leaves standing.
pub struct Structural<'a>(pub &'a Context<'a>);

impl Families for Structural<'_> {
    fn induct(&self, name: &Global) -> Option<&InductDecl> {
        self.0.induct_decl(name)
    }

    fn struct_(&self, name: &Global) -> Option<&StructDecl> {
        self.0.struct_decl(name)
    }

    fn sets_curried_apart(&self) -> bool {
        false
    }

    fn pairs_sorts(&self) -> bool {
        true
    }
}

/// The reading of a caller that holds two spellings of one term to one instance, or carries one to the other — a refinement key's hit and the reduction table's second door: no family and no definition, so every level is compared where it stands, nothing is set apart as curried, and sorts are paired beside levels, a sort being as much a part of an instance as a level is.
pub struct EveryPosition;

impl Families for EveryPosition {
    fn induct(&self, _: &Global) -> Option<&InductDecl> {
        None
    }

    fn struct_(&self, _: &Global) -> Option<&StructDecl> {
        None
    }

    fn sets_curried_apart(&self) -> bool {
        false
    }

    fn pairs_sorts(&self) -> bool {
        true
    }
}

/// Record each of `names`' variance vectors on its registry entry: the families of one group, analyzed together as that group finalizes, so a later item that compares two of their instances reads them.
///
/// Every earlier family's vector answers from the registry. A solved metavariable is spliced in first; one still unsolved is read as mentioning every level, its solution being free to. A reduction the budget refuses reads the same way, and the group is refused for the budget: the vector it leaves claims less than the families' own, and on record it would refuse two instances a later item compares, with no word of the budget.
pub fn record_variances(context: &mut Context, names: &[Global]) -> Result<(), Error> {
    profile!("record_variances");
    let (inducts, structs) = spliced(context, names);

    let VarianceVectors { vectors, exhausted } =
        variance_vectors(context, Analyzed::of(&inducts, &structs));
    if let Some((walked, error)) = exhausted {
        return Err(error.in_declaration([walked]));
    }
    for (name, vector) in vectors {
        if let Some(declaration) = context.induct_decl(&name).cloned() {
            context.update_induct(&name, declaration.with_variances(vector));
        } else if let Some(declaration) = context.struct_decl(&name).cloned() {
            context.update_struct(
                &name,
                StructDecl {
                    variances: vector,
                    ..declaration
                },
            );
        }
    }

    Ok(())
}

/// The levels still open that the families among `names` hold, the group they close with: what an instance of one holds in its index types, payloads, fields and targets, read by the walk their vectors are computed by once their levels have closed ([`record_variances`]). `None` where a telescope may hold any level, a metavariable in it being still unsolved.
///
/// A level it reports is one two instances would be told apart by, so it is the family's parameter. A level of a telescope it does not report is one no instance holds. A reduction the budget refuses reads its term as holding every level it carries, and is no error here: what is reported claims less.
pub fn family_levels(context: &mut Context, names: &[Global]) -> Option<BTreeSet<UniverseMetaId>> {
    profile!("family_levels");
    let (inducts, structs) = spliced(context, names);
    let found = held_by(context, Analyzed::of(&inducts, &structs));
    if found.every {
        return None;
    }

    Some(
        found
            .heads
            .into_iter()
            .filter_map(|head| match head {
                LevelHead::Meta(meta) => Some(meta),
                LevelHead::Param(_) => None,
            })
            .collect(),
    )
}

/// The registry entries of `names` with every solved metavariable spliced into their telescopes: what the analysis reads of a group as it closes.
fn spliced(
    context: &Context,
    names: &[Global],
) -> (BTreeMap<Global, InductDecl>, BTreeMap<Global, StructDecl>) {
    let mut inducts = BTreeMap::new();
    let mut structs = BTreeMap::new();
    for name in names {
        if let Some(declaration) = context.induct_decl(name).cloned() {
            let arity = zonk_solved_term_metas(context, declaration.arity());
            let spliced = declaration.with_arity(arity).with_cases(|case| {
                case.rewritten(|payload| zonk_solved_term_metas(context, payload))
            });
            inducts.insert(*name, spliced);
        } else if let Some(declaration) = context.struct_decl(name).cloned() {
            let spliced = StructDecl {
                arity: zonk_solved_term_metas(context, &declaration.arity),
                ..declaration
            };
            structs.insert(*name, spliced);
        }
    }

    (inducts, structs)
}

/// The marks of the binders one spine applies a definition of `type_` and `body` in full by: those of the function type `type_` comes to, and none where it comes to no other. A name for a function type is the type it names, so `def Family: Type = (Type) -> Type` gives what is declared at `Family` the one binder an arrow written out would.
///
/// **The type is reduced only where neither term states them.** A written arrow does, and so does a body written as a function, a function and its type being one only where they take the same binders in the same calls, and so does a body written as a value that is no function, as a witness's is. What is left is a definition whose body is a name, a call or a match; a proof among them has none counted, irrelevance comparing it at nothing, so no proposition is run to count its binders.
pub fn outer_marks(
    context: &mut Context,
    type_: &Term,
    body: &Term,
) -> Result<Vec<Plicity>, Error> {
    let written = |term: &Term| match &**term {
        Subterm::FuncType(FuncType { telescope, .. }) => Some(telescope.marks()),
        Subterm::Func(Func { telescope, .. }) => Some(telescope.marks()),
        Subterm::Struct(_) | Subterm::Tuple(_) | Subterm::Variant(_) => Some(Vec::new()),
        _ => None,
    };
    if let Some(marks) = written(type_).or_else(|| written(body)) {
        return Ok(marks);
    }
    if is_proof_in(context, &mut Opened::default(), type_)? {
        return Ok(Vec::new());
    }

    Ok(written(&reduce_with(context, type_)?).unwrap_or_default())
}

/// `body` beneath the binders it is written with, where it is a function: what its definition is, applied in full, since a function takes the binders its type does.
fn beneath_its_binders(body: &Term) -> &Term {
    match &**body {
        Subterm::Func(Func { telescope, .. }) => telescope.terminal(),
        _ => body,
    }
}

/// What a definition of `type_` and `body` files of where its universe parameters reach its value, read where its levels have closed: its own vector ([`definition_variances`]), its fields' ([`field_variances`]) and the field of a binder it is ([`parameter_field`]), with the count they are read at ([`outer_marks`]).
pub fn definition_vectors(
    context: &mut Context,
    universe_context: &UniverseContext,
    type_: &Term,
    body: &Term,
) -> Result<Vectors, Error> {
    let parameter_field = parameter_field(body);
    if universe_context.parameter_count == 0 && parameter_field.is_none() {
        return Ok(Vectors::default());
    }
    let marks = outer_marks(context, type_, body)?;

    Ok(Vectors {
        variances: definition_variances(context, universe_context, type_, body, &marks)?,
        field_variances: field_variances(universe_context, body),
        parameter_field,
        applied_by: marks.len(),
    })
}

/// Which of a definition's universe parameters its value holds, read where its levels have closed: one entry per parameter of `universe_context`, none for a definition that takes none.
///
/// **A definition that answers a type is walked.** Its body is applied at a fresh binder for each of `marks`, those it is applied in full by, and read as a family's telescopes are ([`held_levels`]). Forcing the application opens the lambdas the body is written as, so a parameter's annotation is never read, and the result sort is not handed over: both bound a level from below and say nothing of what the value holds. A lambda left inside the reduct is read with its binders' types, the certifier comparing them where two lambdas meet at no function type, and what the walk cannot see through marks every level it carries.
///
/// **Any other definition is read as written.** Every level its body mentions beneath its own binders is held. The walk forces each closed part of what it reads, which for a type is how an alias is seen through and for a function's body is its closed computations run, the cost a vector exists to save; and a level a value's term mentions is nearly always one its instances differ in.
///
/// Either way a vector claims an irrelevance only where unfolding two instances at the same arguments gives one term, which is what lets conversion require nothing of that level. A reduction the budget refuses refuses the definition, as it refuses a family's group ([`record_variances`]): read as holding every level it carries, it left a vector that claims less, and every later comparison of two instances unfolded them through the reduction that had outrun this one.
fn definition_variances(
    context: &mut Context,
    universe_context: &UniverseContext,
    type_: &Term,
    body: &Term,
    marks: &[Plicity],
) -> Result<Vec<Variance>, Error> {
    let parameters = universe_context.parameter_count;
    if parameters == 0 {
        return Ok(Vec::new());
    }
    profile!("definition_variances");

    // A body that mentions no level holds none, whatever it answers.
    let is_type = !universe_params(body).is_empty() && is_type_valued(context, type_)?;
    let held: Box<dyn Fn(UniverseParam) -> bool> = match is_type {
        true => {
            let applied = match marks.is_empty() {
                false => {
                    let arguments = marks
                        .iter()
                        .map(|mark| (*mark, Term::free_var(&context.fresh(None))))
                        .collect::<Vec<_>>();

                    Term::apply_marked(body.clone(), arguments)
                }
                true => body.clone(),
            };
            let mut found = held_levels(context, &[applied]);
            if let Some(error) = found.exhausted.take() {
                return Err(error);
            }

            Box::new(move |parameter| found.holds(LevelHead::Param(parameter)))
        }
        false => {
            let written = universe_params(beneath_its_binders(body));

            Box::new(move |parameter| written.contains(&parameter))
        }
    };

    Ok((0..parameters)
        .map(|index| match held(UniverseParam(index)) {
            true => Variance::Invariant,
            false => Variance::Irrelevant,
        })
        .collect())
}

/// The levels the members of `group` hold, read once for the group where it is shown to end (`totality`): every level a member's body mentions as written beneath its own leading binders, joined over the members. A member's body names the group's members by its own bound locals, which carry no level, so two instances of the group unfold to terms apart only where a body mentions a level, and again only there one round further in — the least fixpoint `curios-analysis`'s `group_held` reads by forcing, read here with nothing reduced, so a body's closed computations, a formatter run on what an arm binds among them, are not run to read it. A mention counts wherever it stands, so it claims no more than the forced reading. `None` for a group not shown to end, whose unfolding neither checker makes, and which is read as written.
pub fn group_levels(group: &RecGroup, totality: Totality) -> Option<BTreeSet<UniverseParam>> {
    totality.is_total().then(|| {
        group
            .iter()
            .flat_map(|member| universe_params(beneath_its_binders(member.body.body())))
            .collect()
    })
}

/// What a member of a recursion files, a definition's vectors ([`definition_vectors`]) of the name `value` its value is: its own vector ([`member_variances`]) and the count it is read at, which `body`, the member's, states where its type does not. A name is no literal and no field of a binder, so there is no other.
pub fn recursive_vectors(
    context: &mut Context,
    universe_context: &UniverseContext,
    type_: &Term,
    value: &Term,
    body: &Term,
    group: Option<&BTreeSet<UniverseParam>>,
) -> Result<Vectors, Error> {
    if universe_context.parameter_count == 0 {
        return Ok(Vectors::default());
    }
    let marks = outer_marks(context, type_, body)?;

    Ok(Vectors {
        variances: member_variances(context, universe_context, type_, value, &marks, group)?,
        applied_by: marks.len(),
        ..Vectors::default()
    })
}

/// Which of a group member's universe parameters its value holds: for a member that answers no type, what its group's members hold ([`group_levels`]); a member that answers a type, or one of a group read as written, as [`definition_variances`] reads any definition. Read as written, the member's name states every level its declaration binds, so a declaration naming the member at two levels would keep both, where conversion holds the two instances one.
fn member_variances(
    context: &mut Context,
    universe_context: &UniverseContext,
    type_: &Term,
    value: &Term,
    marks: &[Plicity],
    group: Option<&BTreeSet<UniverseParam>>,
) -> Result<Vec<Variance>, Error> {
    match group {
        Some(held) if held.is_empty() || !is_type_valued(context, type_)? => Ok((0
            ..universe_context.parameter_count)
            .map(|index| match held.contains(&UniverseParam(index)) {
                true => Variance::Invariant,
                false => Variance::Irrelevant,
            })
            .collect()),
        _ => definition_variances(context, universe_context, type_, value, marks),
    }
}

/// Which of a record-valued definition's universe parameters each field of its value holds, read where its levels have closed: one vector per field of the struct or tuple literal its body is beneath its own binders, each one entry per parameter of `universe_context`, and none for any other definition or one that takes no parameter.
///
/// A field is read as written, every level its value mentions held, its binders' annotations among them: a projection of the definition applied in full unfolds to that value, whether or not it is applied in turn, and two lambdas apart in an annotation alone are decided by the type they meet at, so a field claims no irrelevance in a level one of its annotations names. What it leaves out is the literal's own instance and the other fields, the levels a witness is polymorphic in where its concept states a sort-valued member and a method projected from it holds none of.
fn field_variances(universe_context: &UniverseContext, body: &Term) -> Vec<Vec<Variance>> {
    let parameters = universe_context.parameter_count;
    if parameters == 0 {
        return Vec::new();
    }

    let fields = match &**beneath_its_binders(body) {
        Subterm::Struct(Struct { fields, .. }) | Subterm::Tuple(Tuple { fields, .. }) => fields,
        _ => return Vec::new(),
    };

    fields
        .iter()
        .map(|field| {
            let written = universe_params(field);
            (0..parameters)
                .map(|index| match written.contains(&UniverseParam(index)) {
                    true => Variance::Invariant,
                    false => Variance::Irrelevant,
                })
                .collect()
        })
        .collect()
}

/// Which of a definition's binders its value is a field of, read where its levels have closed: the value beneath the definition's own binders a projection, by slot, of one of them, and `None` for any other definition ([`crate::Vectors::parameter_field`]).
fn parameter_field(body: &Term) -> Option<ParameterField> {
    let Subterm::Func(Func { telescope, .. }) = &**body else {
        return None;
    };
    let Subterm::Proj(Proj { head, field }) = &**telescope.terminal() else {
        return None;
    };
    let Subterm::Var(var) = &**head else {
        return None;
    };
    // Beneath the telescope's binders the nearest is index 0, so a binder's index counts back from the last.
    let parameter = telescope.len().checked_sub(var.as_bound()? + 1)?;

    Some(ParameterField {
        parameter,
        slot: field.slot(),
    })
}

/// The levels `type_`, a declaration's signature while its levels are still open, holds where conversion compares them: in each of its domains and in a terminal that is no sort, at a position no family or definition is irrelevant in. They are what [`UniverseSolver::finalize`](crate::UniverseSolver::finalize) holds as the declaration's parameters.
///
/// A terminal sort is unread, cumulativity lifting it, and every other part is read as it is written ([`compared_in`]). Where a part may hold any level, every level the signature mentions is held.
pub fn compared_levels(context: &mut Context, type_: &Term) -> BTreeSet<UniverseMetaId> {
    profile!("compared_levels");
    let type_ = &zonk_solved_term_metas(context, type_);
    let mut parts = Vec::new();
    let mut terminal = type_.clone();
    loop {
        let rest = match &*terminal {
            Subterm::FuncType(FuncType { telescope, .. }) => {
                let mut cursor = telescope.cursor();
                while let Some(Entry { domain, .. }) = cursor.entry() {
                    parts.push(domain);
                    cursor.advance(Term::free_var(&context.fresh(None)));
                }
                cursor.body()
            }
            _ => None,
        };
        match rest {
            Some(rest) => terminal = rest,
            None => break,
        }
    }
    if !matches!(&*terminal, Subterm::Sort(_)) {
        parts.push(terminal);
    }

    compared_in(context, &parts).unwrap_or_else(|| context.universe_metas_in(type_))
}

/// The levels still open that `parts` hold where two instances of them would be compared, or `None` where a part may hold any.
///
/// **Read by the alignment conversion reads two terms by.** Each part is aligned with itself one level up ([`Term::level_differences`]), so every level it carries is one pair, set apart by the position it stands at as the alignment sets it apart between two terms: compared, at a position a vector calls irrelevant, or at a function short of its application, a bare former or a lambda's binder annotation, which eta applies before either side is read. A level in a compared pair is held. So what a declaration keeps is what conversion would be asked to equate between two instances of it, by the one reading of which positions those are, and nothing is reduced to say so: an applied definition answers by the vector it finished with.
///
/// That holds a level reduction would have dropped, in an argument a definition's value never reads, which costs a parameter and commits nothing. A metavariable still unsolved may be solved with any level, so a part that holds one answers `None`.
fn compared_in(context: &Context, parts: &[Term]) -> Option<BTreeSet<UniverseMetaId>> {
    let mut held = BTreeSet::new();
    for part in parts {
        if part.has_metavar() {
            return None;
        }
        let lifted = rewrite_universe_levels(part, |level: &Level| level.succ()).ok()?;
        let differences = part.level_differences(&lifted, |_| false, context)?;
        held.extend(
            differences
                .compared
                .iter()
                .flat_map(|(level, _)| level.metas()),
        );
    }

    Some(held)
}

/// The levels still open that `body`, a declaration's that answers a type ([`body_is_unfolded_to`]), holds where conversion compares them once an occurrence of it is unfolded. A level among them that the body alone mentions is the declaration's parameter as a signature's is, where any other body level is a classifier nothing can observe.
///
/// The body is read as a signature's parts are ([`compared_in`]), as it is written: a binder's annotation is unread, being the signature's to hold, and a member of a group is read as a `def` is, its siblings standing as the names they are assumed under. Where the body may hold any level, every level it mentions is held.
///
/// `lifted` are the levels of the declaration's result sort alone, and none of them is held, nor any level conversion has joined to one: a body restates the sort it answers at wherever it says what it answers, in a match's goal, and cumulativity lifts the result there as at the signature's terminal.
pub fn body_levels(
    context: &Context,
    body: &Term,
    lifted: &BTreeSet<UniverseMetaId>,
) -> BTreeSet<UniverseMetaId> {
    profile!("body_levels");
    let body = zonk_solved_term_metas(context, body);
    let held = compared_in(context, slice::from_ref(&body))
        .unwrap_or_else(|| context.universe_metas_in(&body));

    let solver = context.universes();
    let lifted = solver.representatives(lifted.iter().copied());
    held.into_iter()
        .filter(|meta| solver.representatives([*meta]).is_disjoint(&lifted))
        .collect()
}

/// Whether the levels of `body`, a declaration's at `type_`, are its callers' where it holds them ([`body_levels`]): it mentions one still open, and answers a type. Asked where every name `type_` calls has its value: a member of a group is asked inside the group, a sibling having none past it.
pub fn body_is_unfolded_to(
    context: &mut Context,
    type_: &Term,
    body: &Term,
) -> Result<bool, Error> {
    Ok(!context.universe_metas_in(body).is_empty() && is_type_valued(context, type_)?)
}

/// Whether a definition of `type_` is a type, or a function answering one: the question positivity asks of a parameter ([`answers_a_type`]), its type reduced at every step, since a name for a sort is no other claim. A proof is none by its proposition's head where a declaration is that head ([`is_proof_in`]), so no such proposition is run to learn that its proof is no type.
fn is_type_valued(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    Ok(!is_proof_in(context, &mut Opened::default(), type_)? && answers_a_type(context, type_)?)
}
