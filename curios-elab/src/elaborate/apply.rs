use {
    super::{Fill, Misaligned, align, check_part, method_call},
    crate::{
        BoundAt, Context, DEAD_ARM_ALLOWANCE, DeadArm, Entailed, Error, Expectation, FunctionTyped,
        HeldFrames, Mode, ParkedWork, RuledOut, Trivial, TypedUse, UnsortedSlot, ask_witness_goal,
        attempt_witness_goal, callee, check_is_sort, contradicted_guard, elaborate, entail,
        entail_law, entail_within, expect_elaborated, is_prop, overruled_guard, pending, proved_as,
        quality_of, reduce_with, refuted_guard, resolved_for_display, run_out, stuck_on_metavar,
        transitively_ground, trivially_inhabited, undetermined_type, zonk_solved_term_metas,
    },
    curios_common::{Plicity, Symbol},
    curios_core::{
        Advance, Apply, ArgumentSite, Bound, Build, CalleeId, Cursor, Entry, Extent, Free, Func,
        FuncType, InductType, Intrinsic, Level, MetavarId, One, Probe, Quality, Reducer, Scope,
        Sort, StructType, Subterm, Telescope, Term, WitnessOrigin, WitnessRole,
    },
    curios_surface::{Lowered, Method, Node, ProofAsked, Transient, embed},
    curios_tracing::profile,
    std::{collections::BTreeSet, slice},
};

pub fn elaborate_func_type(
    context: &mut Context,
    ft: &FuncType<Lowered>,
) -> Result<(Term, Term), Error> {
    let (rebuilt, sort, _) = elaborate_func_type_sized(context, ft)?;
    Ok((rebuilt, sort.term()))
}

/// [`elaborate_func_type`], with the level typing read each domain at handed back beside the type and its sort, in order: what a struct's parameters are sized by, its former's type being a function type over them.
pub fn elaborate_func_type_sized(
    context: &mut Context,
    ft: &FuncType<Lowered>,
) -> Result<(Term, Sort, Vec<Level>), Error> {
    // One walk, each domain opened once at the binders before it, rather than a recursion reopening the rest per binder.
    let mut domains: Vec<(Plicity, Free, Term)> = Vec::new();
    // The level of each domain, a proposition's among them, as typing read it.
    let mut levels = Vec::new();
    let (output, output_sort) = context.with_frame(|context| {
        let mut cursor = ft.telescope.cursor();
        while let Some(Entry { mark, domain: ty, .. }) = cursor.entry() {
            let (domain, domain_sort) = match check_is_sort(context, &ty) {
                Ok(checked) => checked,
                Err(error) => return Err(refused_entry(context, &ty, cursor, error)),
            };
            levels.push(domain_sort.level);
            // A definition sugar's parameter is one written binder in its type and in its lambda, so a proof written under it here credits it as one written in the body does.
            let name = cursor.advance_labelled(|label| context.fresh_from(label));
            // Assume the *rebuilt* domain: insertion saturates applications during elaboration, and a lowered (under-applied) type leaking into later reduction would open a telescope at the wrong arity. A `use` binder additionally joins the witness scope: the rest of the type may itself need resolution through it.
            if mark == Plicity::Witness {
                check_witness_domain(context, &domain)?;
            }
            context.enter(&name, &domain, mark);
            domains.push((mark, name, domain));
        }

        let output = cursor.body().expect("a cursor past every entry");
        let (output, output_sort) = check_is_sort(context, &output)?;

        // An `@` member is filled by unification, which needs a later type to mention it, and resolution answers only `use` slots. One at a concept's type that nothing later mentions could only ever be written out, so every call leaving it out would fail far from here, as an implicit that was not inferred: refused where it is declared, beside the dual [`check_witness_domain`] refuses. One a later type does mention — `@from: Key(K)` beside `map: Map(K, use from, V)` — is determined, and stays.
        for (index, (mark, name, domain)) in domains.iter().enumerate() {
            let mentioned = || {
                domains[index + 1..]
                    .iter()
                    .map(|(_, _, later)| later)
                    .chain([&output])
                    .any(|later| later.mentions_free(name))
            };
            if *mark != Plicity::Implicit || mentioned() {
                continue;
            }
            let reduced = reduce_with(context, domain)?;
            if matches!(&*reduced, Subterm::StructType(struct_type) if context.concept(&struct_type.name).is_some())
            {
                return Err(Error::implicit_concept_member_unfillable(domain.clone())
                    .at_opt(domain.extent()));
            }
        }

        Ok::<_, Error>((output, output_sort))
    })?;

    let rebuilt = Term::func_type_marked(domains, output);

    // Sized from its parts' sorts as typing read each, a Π into a proposition being one: where the certifier types it, which reads a part as it is written. Sized from the parts' reducts, a part whose written type sits above its reduct's, a call typed by its codomain or an occurrence at a level its value drops, leaves the former below the sort the certifier finds.
    let domains = levels.clone();
    levels.push(output_sort.level);
    let sort = Sort {
        quality: output_sort.quality,
        level: Level::max(levels),
    };
    Ok((rebuilt, sort, domains))
}

/// What refuses the entry `cursor` stands at, whose type `domain` was refused with `error`: that it reads a dictionary written after it, where the type checks once the entries after it are in scope as far as one of its `use` members, and `error` otherwise.
///
/// Asked as a report asks ([`Context::reporting`], [`Context::asking`]), so nothing it tries is left behind, and an asking that ran out before it found a premise is said beside `error` ([`Error::ran_out`]). An oracle holds no type to its privacy, so a type that checks there with nothing added was refused for another reason.
pub fn refused_entry<B: Bound<Lowered>>(
    context: &mut Context,
    domain: &Lowered,
    mut cursor: Cursor<'_, B, Lowered>,
    error: Error,
) -> Error {
    let is_premise = |mark| mark == Plicity::Witness;
    if !cursor.rest().marks().into_iter().skip(1).any(is_premise) {
        return error;
    }

    let (answering, ran_out) = context.reporting(|context| {
        let answering = context.asking(|context| {
            context.with_frame(|context| {
                let is_sort = |context: &mut Context, domain: &Lowered| {
                    context.with_oracle(|context| check_is_sort(context, domain))
                };
                if is_sort(context, domain).is_ok() {
                    return Ok(None);
                }

                cursor.advance_labelled(|label| context.fresh_from(label));
                while let Some(Entry {
                    mark,
                    domain: later,
                    ..
                }) = cursor.entry()
                {
                    let name = cursor.advance_labelled(|label| context.fresh_from(label));
                    // One that reads the refused entry, or another left out here, does not check and answers nothing.
                    let Ok((premise, _)) = is_sort(context, &later) else {
                        continue;
                    };
                    context.enter(&name, &premise, mark);
                    if is_premise(mark) && is_sort(context, domain).is_ok() {
                        return Ok(Some(zonk_solved_term_metas(context, &premise)));
                    }
                }

                Ok(None)
            })
        });

        (answering, context.is_spent())
    });

    match answering {
        Ok(Some(premise)) => Error::premise_written_after(premise).at_opt(domain.extent()),
        Ok(None) | Err(_) if ran_out => error.ran_out(),
        Ok(None) | Err(_) => error,
    }
}

/// Refuse a written `use` binder whose type is not a concept application.
///
/// Resolution answers a `use` slot with a concept's witness and nothing else, so a binder at any other type could only ever be filled by writing its argument out, and every call that omitted it failed at resolution — far from the declaration, naming whatever the type happened to reduce to. A type still stuck on an unsolved metavariable — headed by one, or an elimination waiting on one — is let through, since it may yet come to a concept application.
pub fn check_witness_domain(context: &mut Context, domain: &Term) -> Result<(), Error> {
    let reduced = reduce_with(context, domain)?;
    let admitted = match &*reduced {
        Subterm::StructType(struct_type) => context.concept(&struct_type.name).is_some(),
        _ => stuck_on_metavar(context, &reduced),
    };
    if admitted {
        return Ok(());
    }

    Err(pending(context, [domain], |reporting, [found]| {
        // Only a hint: a sort that cannot be computed must not hide the refusal it decorates.
        let proposition = is_prop(reporting, &found).unwrap_or(false);

        Error::use_parameter_not_a_concept(found, proposition)
    })
    .at_opt(domain.extent()))
}

/// Where each slot of a call sits among the slots of its own kind — the position a report names it by, whether it was written or filled: "its 2nd 'use' premise". Every slot a walk visits passes through [`SlotPositions::next`] in telescope order.
#[derive(Default)]
pub struct SlotPositions {
    explicit: usize,
    implicit: usize,
    witness: usize,
}

impl SlotPositions {
    /// The 0-based position of the next slot of `plicity` among the slots of its kind, advancing past it.
    pub fn next(&mut self, plicity: Plicity) -> usize {
        let counter = match plicity {
            Plicity::Explicit => &mut self.explicit,
            Plicity::Implicit => &mut self.implicit,
            Plicity::Witness => &mut self.witness,
        };
        let position = *counter;
        *counter += 1;
        position
    }
}

/// The proof of `bound`, asked in the right side of a `&&` or a `||`, from what stands outside every such side it is in. `None` where it is in none, where it is no proposition or waits on a metavariable, where it names a local bound inside, and where nothing outside proves it on a first allowance.
///
/// **Asked ahead of what the left sides say.** The left of `i < n && …` decides `i < n` by the equation its arm records, and a proof read off that holds in the arm alone, so the condition it stands in states nothing by itself: a fact or a bound that joins it is not read as its halves. Where a hypothesis says as much, the proof is that one, as it would be written, and the condition rests on its left only where nothing else says what it needs.
///
/// **Every right side at once**, so a bound is asked twice at the most however many conditions stand before it. And standing outside them, not with their equations withheld where the bound is: a proof may hold a match of its own, whose arms would be withheld as well.
///
/// **And held to the bound where it lands** ([`proved_as`]): a match of the right side's own may stand between, whose arm computes a term of the bound further, or types a local the proof names at another type. What is no proof there is not kept, and the bound is asked where it stands.
///
/// **What holding it joined stays, as it does for the same proof written out.** A hypothesis that states the bound through `<` is read there by the left side's equation, which joins the levels the two are written at, as `@g` would. Undone, the join would be made again at the next bound, and each undoing takes the reduced spelling of every condition a question was asked for ([`Context::rollback_solutions`]): a row of conditions on one read would settle all those before it again at each.
fn proved_outside(context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
    let Some(outside) = context.outside_right_sides() else {
        return Ok(None);
    };
    if context.entailing() || !is_prop(context, bound).probed()?.unwrap_or(false) {
        return Ok(None);
    }
    let bound = zonk_solved_term_metas(context, bound);
    let bound = context.by_value(&bound);
    let here = context.hold_frames();
    let names_inside = bound
        .mentions()
        .locals()
        .any(|name| here.binds_locally(name) && !outside.binds_locally(name));
    if names_inside || context.any_unsolved_past_its_group([&bound]) {
        return Ok(None);
    }

    context.kept_where(
        |context| {
            context
                .within_first_allowance(&bound, |context| {
                    let found = context.standing_alone_on(&outside, |context| {
                        let reduced = match trivially_inhabited(context, &bound)? {
                            Trivial::Proof(proof) => return Ok(Some(proof)),
                            Trivial::Reduct(reduced) => reduced,
                        };
                        let allowance = context.first_allowance();

                        Ok::<_, Error>(match entail_within(context, &bound, &reduced, allowance)? {
                            Entailed::Proved(proof) => Some(proof),
                            Entailed::Refused(_) => None,
                        })
                    })?;
                    let Some(proof) = found else {
                        return Ok(None);
                    };

                    Ok(proved_as(context, &bound, embed(&proof))?.map(|_| proof))
                })
                .map(Option::flatten)
        },
        |proved| matches!(proved, Ok(Some(_))),
    )
}

/// Fill an omitted `@` slot: a fresh metavariable, or the proof of a bound the facts in scope already decide. An omitted `use` slot is [`insert_witness_argument`]'s, and a plain slot of a call is never omitted. A structure's parameters are: a literal under a bare name leaves out the plain ones with the `@` ones, as its constructor would, so `site` holds the slot's own mark. `origin` is the application node — the extent anchor.
pub fn insert_implicit_argument(
    context: &mut Context,
    type_: &Term,
    site: ArgumentSite,
    origin: &Lowered,
) -> Result<Term, Error> {
    // An obligation already decided in the goal's favour is filled here, because *here* is where the facts that decide it are in scope: a scrutinee refinement lives only inside its arm, so an index guarded by `i < len(b)` has its bound established in the arm the call sits in, and the inhabitant written here sits inside that arm. One that follows from the facts in scope is proved here for the same reason ([`crate::entail`]). A bound not yet decided because its subject still waits on a metavariable — one a later argument or the expectation pins — is parked instead, and filled once the subject is known ([`attempt_discharge`]); one waiting only on a recursive member's slot is asked of that procedure first ([`waits_past_its_group`]).
    //
    // A proof stands however a metavariable is solved, and a refusal does not: the procedure read the scope as well as the bound, so one refused under a scope that still holds an unsolved metavariable is parked too, and asked again as each is solved.
    let credited = context.credited_mark();
    if let Some(proof) = proved_outside(context, type_)? {
        let asked = origin.extent().map(|at| ProofAsked { at, case: false });
        context.place_credited(credited, asked);
        return Ok(proof);
    }
    let reduced = match trivially_inhabited(context, type_)? {
        Trivial::Proof(proof) => return Ok(proof),
        Trivial::Reduct(reduced) => reduced,
    };

    // Whether the slot is a bound or a value is decided here where its sort is, and kept on the birth record for the report an unsolved one becomes — with what the bound reduced to, when that is an inductive type the report can name. Where a later argument is yet to say the sort, the slot is asked again as the item drains ([`UnsortedSlot`]).
    let proposition = is_prop(context, type_).probed()?.unwrap_or(false);
    let waiting = proposition && waits_on_metavariable(context, &reduced);
    let mut scope_waits = false;
    let mut refusal = None;
    if proposition && !waits_past_its_group(context, &reduced) {
        let credited = context.credited_mark();
        match entail(context, type_, &reduced)? {
            Entailed::Proved(proof) => {
                let asked = origin.extent().map(|at| ProofAsked { at, case: false });
                context.place_credited(credited, asked);
                return Ok(proof);
            }
            Entailed::Refused(refused) => refusal = Some(refused),
        }
        let frames = context.hold_frames();
        scope_waits = context.any_unsolved(frames.terms());
    }
    let reduct = (proposition && says_more(&reduced)).then_some(reduced);
    let (slot, hole) =
        context.fresh_metavar(type_.clone(), origin.extent(), site, proposition, reduct);
    if let Some(refusal) = refusal {
        context.note_refusal(slot, *refusal);
        // Its subject waits on nothing, so the refusal is reported as it stands unless the scope brings a retry.
        if !waiting {
            note_dead_guard(context, slot);
        }
    }
    if waiting || scope_waits {
        context.park(
            ParkedWork::Discharge {
                slot,
                bound: type_.clone(),
                at: BoundAt::Argument,
            },
            origin.clone(),
        );
    }
    if !proposition && let Some(Some(Quality::Meta(_))) = quality_of(context, type_).probed()? {
        context.note_unsorted(UnsortedSlot {
            slot,
            type_: type_.clone(),
            origin: origin.clone(),
        });
    }
    Ok(hole)
}

/// Fill an omitted `use` slot: a fresh metavariable and its resolution goal. `named` says whether what follows the slot in its telescope mentions its binder — a later parameter's type or the result type — and so whether unification can give the slot a dictionary. One it can waits for its term ([`attempt_witness_goal`]), so that a part read later names the dictionary whichever of the two the walk reaches first; one it cannot has resolution as its one source, and is asked of it ([`ask_witness_goal`]). `served` is the written argument the premise lets the call take, where one does ([`served_slot`]): the goal is anchored there rather than at `origin`, the call, and named by it.
pub fn insert_witness_argument(
    context: &mut Context,
    type_: &Term,
    func: &CalleeId,
    origin: &Lowered,
    position: usize,
    named: bool,
    served: Option<&Lowered>,
) -> Result<Term, Error> {
    let role = match served {
        Some(_) => WitnessRole::Argument(position),
        None => WitnessRole::Premise(position),
    };
    let origin = served.unwrap_or(origin);
    let provenance = WitnessOrigin {
        func: func.clone(),
        role: Some(role),
    };
    let (id, metavar) =
        context.fresh_witness_metavar(type_.clone(), origin.extent(), provenance.clone());
    match named {
        true => attempt_witness_goal(context, id, type_, provenance, origin)?,
        false => ask_witness_goal(context, id, type_, provenance, origin)?,
    }

    Ok(metavar)
}

/// Try a bound standing as the hole `slot` once more: fill the hole if the bound has come to truth, record what it reduced to if it came to anything else, and answer whether it still waits on a metavariable: one its reduct holds, or, where the procedure refused it, one its scope does.
///
/// The fill is a metavariable solution, so the bound is reduced as re-validation judges one: where the slot was born, under its guards and no others ([`Context::at_birth`]). A bound true under the guard of the arm the call sits in is filled on retry as it would have been at insertion, and the fill cannot leave that arm: a solution for a metavariable born outside it that mentions the unfilled slot is not contained in that metavariable's birth context and waits, and once the slot is filled it is re-validated without the guard. A bound true only under a guard the slot was not born under stays unfilled and is reported. A bound that follows from the facts in scope under those refinements is proved there as well ([`crate::entail`]).
///
/// The `False` a leaf no arm reaches waits behind (`at` a case's) is searched and waits as an argument's bound is, and what follows its refusal is an argument's alone: the bound's site, its dead guard and its reduct are what an omitted argument's report names, and a case's report is its own ([`MetaEntry::unreached`](crate::MetaEntry::unreached)).
pub fn attempt_discharge(
    context: &mut Context,
    slot: MetavarId,
    bound: &Term,
    at: BoundAt,
) -> Result<bool, Error> {
    if context.metavar_solution(slot).is_some() {
        return Ok(false);
    }
    let (birth, written) = context
        .metavar_entry(slot)
        .map(|entry| (entry.frames().clone(), entry.written()))
        .expect("a bound's slot has a birth record");
    if matches!(at, BoundAt::Argument) {
        let credited = context.credited_mark();
        if let Some(proof) = context.at_birth(&birth, |context| proved_outside(context, bound))? {
            context.place_credited(credited, written.map(|at| ProofAsked { at, case: false }));
            context.solve_metavar(slot, proof);
            return Ok(false);
        }
    }
    let reduced = match context.at_birth(&birth, |context| trivially_inhabited(context, bound))? {
        Trivial::Proof(proof) => {
            context.solve_metavar(slot, proof);
            return Ok(false);
        }
        Trivial::Reduct(reduced) => reduced,
    };
    if waits_past_its_group(context, &reduced) {
        return Ok(true);
    }
    let credited = context.credited_mark();
    match context.at_birth(&birth, |context| match at {
        BoundAt::Law => entail_law(context, bound, &reduced),
        BoundAt::Argument | BoundAt::Case => entail(context, bound, &reduced),
    })? {
        Entailed::Proved(proof) => {
            let case = matches!(at, BoundAt::Case);
            context.place_credited(credited, written.map(|at| ProofAsked { at, case }));
            context.solve_metavar(slot, proof);
            return Ok(false);
        }
        Entailed::Refused(refusal) => context.note_refusal(slot, *refusal),
    }
    // Waiting on the group's own members alone: reduction may yet decide the bound once they are defined.
    if waits_on_metavariable(context, &reduced) {
        return Ok(true);
    }
    let scope_waits = context.any_unsolved(birth.terms());
    if !matches!(at, BoundAt::Argument) {
        return Ok(scope_waits);
    }
    note_dead_guard(context, slot);
    if says_more(&reduced) {
        context.note_reduct(slot, reduced);
    }
    Ok(scope_waits)
}

/// Record on `slot`, a bound given up, why the arm it was born in is never taken, where a guard says so ([`dead_guard`]), or that asking spent its allowance. The bound is reported once its arm has closed, by a walk that cannot reduce a guard, so the reason is found here and kept ([`MetaEntry::dead_arm`](crate::MetaEntry)). An arm its scrutinee's indices rule out says so already, by the frames the slot was born under.
fn note_dead_guard(context: &mut Context, slot: MetavarId) {
    let Some(entry) = context.metavar_entry(slot) else {
        return;
    };
    if entry.frames().dead_arm().is_some() {
        return;
    }

    let frames = entry.frames().clone();
    match dead_guard(context, &frames) {
        Ok(Some((told, dead))) => context.note_dead_arm(slot, told, dead),
        Ok(None) => {}
        Err(_spent) => context.note_ran_out(slot),
    }
}

/// Why the arm a bound given up under `frames` was born in is never taken, where a guard says so: each arm around the call is asked what an error leaving it is asked, innermost first. Whether its own guard is always another case is asked on the frames beneath the arm ([`refuted_guard`]): the arm restates every equation around it in its own frame, so with that frame withheld none would answer. Whether it contradicts a guard around it is asked on the frames as far as its own ([`contradicted_guard`]). Where no arm says so, whether the guards contradict one another is asked once, on all the frames the slot was born under ([`overruled_guard`]). Each is asked as if no other frame stood ([`Context::standing_alone_on`]), since a guard set aside stands as it is spelled and computes to nothing. The first question that spends its allowance ends the search. The reason comes with what it is told of there.
fn dead_guard(
    context: &mut Context,
    frames: &HeldFrames,
) -> Result<Option<(RuledOut, DeadArm)>, Error> {
    let arms = frames.arms();
    let Some((innermost, ..)) = arms.first() else {
        return Ok(None);
    };
    let (told, side) = (frames.ruled_out(innermost), innermost.right_side_of());
    for (arm, guard, case) in arms {
        let dead = context.aside(DEAD_ARM_ALLOWANCE, |context| {
            let own = context.standing_alone_on(&arm.outside(), |context| {
                refuted_guard(context, &guard, &case)
            })?;
            match own {
                Some(dead) => Ok(Some(dead)),
                None => {
                    context.standing_alone_on(&arm, |context| contradicted_guard(context, &arm))
                }
            }
        })?;
        if let Some(dead) = dead {
            return Ok(Some((
                frames.ruled_out(&arm),
                dead.told_after(arm.right_side_of()),
            )));
        }
    }
    let dead = context.aside(DEAD_ARM_ALLOWANCE, |context| {
        context.standing_alone_on(frames, overruled_guard)
    })?;

    Ok(dead.map(|dead| (told, dead.told_after(side))))
}

/// Retry a parked discharge standing on the frames it was parked under ([`attempt_discharge`]), parking it again while it still waits.
pub fn retry_discharge(
    context: &mut Context,
    slot: MetavarId,
    bound: Term,
    at: BoundAt,
    origin: Lowered,
    frames: HeldFrames,
) -> Result<(), Error> {
    let waiting = context.standing_on(&frames, |context| {
        attempt_discharge(context, slot, &bound, at)
    })?;
    if waiting {
        context.repark(ParkedWork::Discharge { slot, bound, at }, origin, frames);
    }
    Ok(())
}

/// Whether a bound's reduct tells its reader more than the bound does: a family it came to, or the `False` a decision that fails is named by ([`Trivial::Reduct`]). A decision still open says what the bound says.
fn says_more(reduct: &Term) -> bool {
    matches!(&**reduct, Subterm::InductType(_) | Subterm::Instance(_))
}

/// Whether a bound's reduct still waits on an unsolved metavariable, so that a later solution may yet bring it to truth: one it mentions, or one a solution of those comes down to, since reduction leaves the argument of a stuck call as it stands. A reduct that waits on none has said all it will, and what is left is what the scope says.
fn waits_on_metavariable(context: &Context, reduct: &Term) -> bool {
    context.any_unsolved([reduct])
}

/// Whether a bound's reduct waits on an unsolved metavariable other than the slot of a recursion's member — what a signature reads a member through while the group is checked, a body reading it by its name alone. A bound waiting on such slots alone is still asked of the procedure that proves a bound from the facts in scope ([`crate::entail`]): a slot may be filled with the very body the bound sits in, and a proof from the facts is written over the spellings in scope, which name the member rather than its slot.
fn waits_past_its_group(context: &Context, reduct: &Term) -> bool {
    reduct
        .metavars()
        .iter()
        .any(|id| context.metavar_solution(*id).is_none() && !context.is_rec_slot(*id))
}

/// The function type `called`, a term at the type `written`, is called at, `written` read as far as its head. A type that is none is refused as a call's head is: by the type as written, and by its reduct where reducing it took a step.
pub fn called_at(context: &mut Context, called: &Term, written: &Term) -> Result<FuncType, Error> {
    let head_type = reduce_with(context, written)?;
    if let Subterm::FuncType(ft) = &*head_type {
        return Ok(ft.clone());
    }
    if let Some(undetermined) = undetermined_type(context, called, &head_type, TypedUse::Call) {
        return Err(undetermined);
    }

    // Whether reducing the type took a step is read here, on the terms as they stand: shown, a reduct stuck on its argument folds back to the call it unfolded, which is the type as written.
    let moved = zonk_solved_term_metas(context, written) != head_type;
    Err(pending(
        context,
        [written, &head_type],
        move |reporting, [written, reduced]| {
            Error::not_a_function(
                resolved_for_display(reporting, &written),
                moved.then(|| resolved_for_display(reporting, &reduced)),
            )
        },
    ))
}

/// `output`, what a call answers, past the run its function's type was read by. Where `written`, that type, is a recursion's call, what follows the parameters may be a call of the same recursion, handed what the run had in hand where a function showed: a state nobody wrote, which a solution, a goal or a report would keep as if someone had. So it is run on until it leaves the recursion.
///
/// One that comes to a function again stays the call it is, for the next call to be read so too, and so does one that waits.
fn past_the_run(context: &mut Context, written: &Term, output: Term) -> Result<Term, Error> {
    let called = |term: &Term| term.called().map(|called| called.name);
    if context.called_member(written).is_none() || called(written) != called(&output) {
        return Ok(output);
    }
    let run = run_out(context, &output).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::reduce_exhausted(output.clone(), refusal)
        })
    })?;

    Ok(run
        .filter(|run| !matches!(&**run, Subterm::FuncType(_)))
        .unwrap_or(output))
}

pub fn elaborate_apply(
    context: &mut Context,
    apply: &Apply<Lowered>,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    profile!("apply::elaborate_apply");
    let Apply { head, arguments } = apply;

    // Insertion provenance: name the applied function in the uninferred-implicit report.
    //
    // Through the spine, not just at its top: a curried call — `Fmt/print(fmt)(a)(b)`, and every partial application — heads the outer apply with another *apply*, so reading only the outermost node would name nothing for exactly the calls a reader most needs named. The innermost reference is the one the program wrote.
    let func_label = match &**head {
        Node::Transient(Transient::Method(Method { concept, field })) => CalleeId::Method {
            concept: *concept,
            field: field.clone(),
        },
        _ => head
            .head_name()
            .map_or(CalleeId::Anonymous, CalleeId::Function),
    };
    let method = matches!(&**head, Node::Transient(Transient::Method(_)));

    let (head, written_type) = elaborate(context, head, Mode::Infer)?;
    // The holes the head's spine leaves open are this call's to await, as the implicits it inserts are: `Eq()(5, b)` reads its arguments against the type the head's own call left open.
    context.adopt(&written_type);
    // One call fills exactly one parameter list: the head's own. A function returning a function is called once per list — `f(a)(b)` — and a list of hidden parameters alone is no exception, so `Eq()(x, y)` is how an all-implicit list is passed on to the one after it. See documentation/design/theory/a-call-fills-one-parameter-group.md.
    let ft = called_at(context, &head, &written_type)?;
    let mut positions = SlotPositions::default();

    // One walk matches the written arguments to the head's slots ([`align`]): the plain ones are the explicit slots, in order, and between two of them the hidden ones written are the first of their run, in order.
    let written = arguments
        .iter()
        .map(|argument| argument.plicity)
        .collect::<Vec<_>>();
    let marks = ft.plicities();
    let explicit = |marks: &[Plicity]| {
        marks
            .iter()
            .filter(|mark| matches!(mark, Plicity::Explicit))
            .count()
    };
    let aligned = align(&marks, &written);
    let named = callee(context, &func_label);
    let fills = aligned
        .map_err(|misaligned| match misaligned {
            Misaligned::Missing => {
                let written = explicit(&written);
                let left_out = ft
                    .telescope
                    .hints()
                    .into_iter()
                    .zip(&marks)
                    .filter(|(_, mark)| matches!(mark, Plicity::Explicit))
                    .skip(written)
                    .map(|(name, _)| name.map(str::to_string))
                    .collect::<Option<Vec<_>>>();
                Error::arguments_left_out(explicit(&marks), written, left_out.unwrap_or_default())
            }
            // Arguments past the list are most often a second list's: where what the call answers is itself a function, the refusal says so. Read off the result with its parameters opened at names of their own, which a result that does not depend on them reduces past; and read where the report is made, which says so where that takes too long.
            Misaligned::Extra { .. } => {
                let parameters = marks
                    .iter()
                    .map(|_| Term::free_var(&context.fresh(None)))
                    .collect::<Vec<_>>();
                let result = ft.telescope.open(&parameters.iter().collect::<Vec<_>>());
                let (expected, got) = (explicit(&marks), explicit(&written));
                let named = named.clone();

                pending(context, [&result], move |reporting, [result]| {
                    let answers_a_function = reduce_with(reporting, &result)
                        .is_ok_and(|result| matches!(&*result, Subterm::FuncType(_)));

                    Error::arguments_past_the_list(expected, got, answers_a_function)
                        .of_callee(named)
                })
            }
            Misaligned::Mark { member, slot } => Error::hidden_member_out_of_order(
                written[member],
                marks[slot],
                ft.telescope.hints()[slot],
            )
            .at_opt(arguments[member].term.extent()),
            // A function that takes no hidden argument of the mark written has no slot an order would find for it.
            Misaligned::Surplus { member } if !marks.contains(&written[member]) => {
                Error::no_hidden_parameter(named.clone(), written[member])
                    .at_opt(arguments[member].term.extent())
            }
            Misaligned::Surplus { member } => Error::hidden_member_without_slot(written[member])
                .at_opt(arguments[member].term.extent()),
        })
        .map_err(|error| error.of_callee(named.clone()))?;

    // Whether the expected type is fully ground. The codomain postponement is only a win when `expect(output, expected)` actually *grounds* the result metavar; if `expected` itself carries an unsolved metavar, that turnaround is flex-flex and the metavar must instead be grounded by the continuation's body — so postponing it would strand the metavar (flex-flex-under-constructor) rather than refine it. When expected is not ground the argument checks eagerly.
    let expected_ground = match &mode {
        Mode::Check(expected) => expected
            .type_
            .metavars()
            .iter()
            .all(|&id| transitively_ground(context, id)),
        Mode::Infer => false,
    };

    // The single walk. Every slot is read in telescope order, and the dependent substitution only ever receives elaborated terms or compiler-born metavariables — the invariant is the code path, not a guard. A written argument is checked at its domain, opened through the elaborated prefix. A form that cannot be checked yet parks as a checking problem whose placeholder stands in the telescope, retried by the wake machinery the moment a solution lands, so a sibling's turnaround retries the parked check before any later slot opens through it: a tuple or a numeral parks itself where its type is stuck, and a lambda is parked here, where a domain of its expected type is stuck or the turnaround will pin its codomain (see `blocked_on_metavar`). What never wakes is answered where this call completes ([`Context::complete`]). A missing hidden slot is inserted at that same true domain.
    let original = ft.telescope.clone();
    let mut elaborated: Vec<Term> = Vec::with_capacity(marks.len());
    let mut cursor = original.cursor();
    let mut index = 0;
    while let Some(Entry {
        mark: plicity,
        hint,
        domain: ty,
        link,
    }) = cursor.entry()
    {
        let position = positions.next(plicity);
        // A hidden argument written `_` holds its slot's place and says nothing, so the slot is filled as one left out is.
        let fill = fills[index].unless_placeholder(plicity, |member| {
            is_placeholder(context, &arguments[member].term)
        });
        let arg = match fill {
            Fill::Written(member) => {
                let written = arguments[member].term.clone();
                let is_function = matches!(&*written, Node::Core(Subterm::Func(_)));
                let pinned = match expected_ground && is_function {
                    true => result_metavars_from(context, &link.opened()),
                    false => BTreeSet::new(),
                };
                // The argument is checked as the slot it fills, which every refusal raised against its type names, the conflict its constraints close among them; a `use` slot's binder goes unnamed, since no program names it.
                let site = ArgumentSite {
                    callee: func_label.clone(),
                    parameter: match plicity {
                        Plicity::Witness => None,
                        _ => hint.map(Symbol::new),
                    },
                    plicity,
                    position,
                };
                let expectation = Expectation::of(ty.clone(), site);
                check_part(context, &written, expectation, &pinned).map_err(|error| {
                    match function_typed(
                        &func_label,
                        plicity,
                        position,
                        &link.opened(),
                        &marks[index + 1..],
                    ) {
                        Some(hint) => error.pointing_at_function(hint),
                        None => error,
                    }
                })?
            }
            Fill::Witness => {
                let served = served_slot(&ty, &link.opened(), &marks[index + 1..])
                    .and_then(|offset| fills[index + 1 + offset].member())
                    .map(|member| &arguments[member].term);
                insert_witness_argument(
                    context,
                    &ty,
                    &func_label,
                    term,
                    position,
                    cursor.binder_used(),
                    served,
                )?
            }
            Fill::Implicit => insert_implicit_argument(
                context,
                &ty,
                ArgumentSite {
                    callee: func_label.clone(),
                    parameter: hint.map(Symbol::new),
                    plicity: Plicity::Implicit,
                    position,
                },
                term,
            )?,
        };
        cursor.advance(arg.clone());
        elaborated.push(arg);
        index += 1;
    }
    let output = cursor.body().expect("a cursor past every entry");
    let output = past_the_run(context, &written_type, output)?;

    // The output carries any parked argument's placeholder, which *blocks* rather than manufacturing a raw substitution's false mismatches — conversion waits on a placeholder, never solving one to what the expectation states in its argument's place — so this turnaround runs unbracketed, a mismatch propagates as genuine, and its pins wake parked checks through the ordinary retry machinery with every discharged obligation's solutions kept.
    let held = |context: &mut Context, call: &Term| match &mode {
        Mode::Check(expected) => expect_elaborated(context, term, call, &output, expected),
        Mode::Infer => Ok(()),
    };

    // A method named by its path is its η-form, so its call is that form opened at the call's arguments: the projection off the witness the call fills, as an operator's is. What is held to the expected type is the application it was written as.
    if method {
        let written = Term::apply_marked(
            head.clone(),
            marks.iter().copied().zip(elaborated.iter().cloned()),
        );
        held(context, &written)?;
        let call = method_call(context, &head, &elaborated.iter().collect::<Vec<_>>());

        return Ok((call.unwrap_or(written), output));
    }

    // The rebuilt application is fully saturated; each argument's mark is its binder's plicity (inserted metavariables recorded like any other argument), so re-elaborating the rebuilt node is stable: every slot is then written, in telescope order, and nothing is minted twice.
    let places = elaborated.iter().map(Term::extent).collect::<Vec<_>>();
    let call = Term::apply_marked(head, marks.iter().copied().zip(elaborated));
    let call = placed(call, &places);
    held(context, &call)?;

    Ok((call, output))
}

/// `call` with each argument it was handed at the place `places` gives it, in their order, where what it applies is a type former.
///
/// Such a call is made as the node it names, by opening the former's η-form at the arguments ([`former_eta`](curios_core::former_eta)). An instantiation leaves what it puts in at the place of the occurrence it replaces, and nobody wrote an η-form's binders, so a call written as a family's index would stand in the type at no place, and a report of the recursion it is of could not show it. The places are put back here, where the arguments are in hand, and not where the node is made: both checkers make one, and neither judges anything by a place.
fn placed(call: Term, places: &[Option<Extent>]) -> Term {
    // The arguments are the last the former took in this call, a hidden one filled ahead among them.
    let at_places = |held: &[Term]| {
        let mut held = held.to_vec();
        for (argument, place) in held.iter_mut().rev().zip(places.iter().rev()) {
            *argument = argument.clone().occurring_at(*place);
        }

        held
    };
    let at_place = |held: &Term| at_places(slice::from_ref(held)).remove(0);
    let of_params = |family: &InductType| {
        Term::from(Subterm::InductType(InductType {
            params: at_places(&family.params),
            ..family.clone()
        }))
    };

    match &*call {
        Subterm::InductType(family) if family.indices.is_empty() => of_params(family),
        Subterm::InductType(family) => Term::from(Subterm::InductType(InductType {
            indices: at_places(&family.indices),
            ..family.clone()
        })),
        // A family at its parameters, short of its indices.
        Subterm::Func(Func { telescope }) => Term::from(Subterm::Func(Func {
            telescope: telescope.map_terminal(|terminal| match &**terminal {
                Subterm::InductType(family) => of_params(family),
                _ => terminal.clone(),
            }),
        })),
        Subterm::StructType(record) => Term::from(Subterm::StructType(StructType {
            params: at_places(&record.params),
            ..record.clone()
        })),
        Subterm::Intrinsic(Intrinsic::IoType(held)) => {
            Term::intrinsic(Intrinsic::IoType(at_place(held)))
        }
        Subterm::Intrinsic(Intrinsic::ListType(held)) => {
            Term::intrinsic(Intrinsic::ListType(at_place(held)))
        }
        Subterm::Intrinsic(Intrinsic::BoxType(held)) => {
            Term::intrinsic(Intrinsic::BoxType(at_place(held)))
        }
        _ => call,
    }
}

/// Whether a written hidden member is the placeholder `_`: a silent hole nothing has birthed, which is what lowering writes for it. A birthed one is a term the compiler supplies — the monad a bind is built at, a parked argument's stand-in — and is an argument like any other; a written `?` is a goal.
pub fn is_placeholder(context: &Context, term: &Lowered) -> bool {
    matches!(&**term, Node::Core(Subterm::Metavar(metavar)) if metavar.is_hole() && context.metavar_entry(metavar.id).is_none())
}

/// For a plain argument just checked, the next explicit parameter of function type, if any: the slot a lambda handed in here was likely meant for.
///
/// A hidden argument is pointed at no plain parameter: the hint is for swapped plain arguments, and an author who wrote `@` or `use` chose a hidden slot on purpose.
fn function_typed(
    function: &CalleeId,
    plicity: Plicity,
    position: usize,
    rest: &Scope<One, Telescope<Term>>,
    later_plicities: &[Plicity],
) -> Option<FunctionTyped> {
    if plicity != Plicity::Explicit {
        return None;
    }
    let mut cursor = rest.body();
    let mut explicit = position + 1;
    for later in later_plicities {
        let Telescope::Cons(_, ty, next, ..) = cursor else {
            break;
        };
        if *later == Plicity::Explicit {
            if matches!(&**ty, Subterm::FuncType(_)) {
                return Some(FunctionTyped {
                    callee: function.clone(),
                    parameter: next.first_hint().map(str::to_string),
                    position: explicit,
                });
            }
            explicit += 1;
        }
        cursor = next.body();
    }

    None
}

/// Past an omitted `use` slot of type `premise`, the first plain slot whose type names a metavariable the premise names, as its offset among `later`: the argument the premise is about, which the call cannot take without it. A premise whose type names none is about no argument still to be read.
fn served_slot(
    premise: &Term,
    rest: &Scope<One, Telescope<Term>>,
    later: &[Plicity],
) -> Option<usize> {
    let named = premise.metavars();
    if named.is_empty() {
        return None;
    }
    let mut cursor = rest.body();
    for (offset, mark) in later.iter().enumerate() {
        let Telescope::Cons(_, ty, next, ..) = cursor else {
            break;
        };
        if *mark == Plicity::Explicit && ty.metavars().iter().any(|id| named.contains(id)) {
            return Some(offset);
        }
        cursor = next.body();
    }
    None
}

/// The metavariables the result `expect` can pin, as seen from one slot: the suffix telescope's terminal with this and every later binder opened as a fresh variable. Only prefix-born metavariables can occur in a slot's own domain — domains open over the prefix — so fresh-var opening of the unvisited suffix is decision-equivalent to a full-argument pre-read of the output, computed only for postponement candidates instead of once per application.
fn result_metavars_from(
    context: &mut Context,
    rest: &Scope<One, Telescope<Term>>,
) -> BTreeSet<MetavarId> {
    let suffix = rest.open(&[&Term::free_var(&context.fresh(rest.first_hint()))]);
    let mut cursor = suffix.cursor();
    while !cursor.is_done() {
        cursor.advance_fresh(|hint| context.fresh(hint));
    }
    cursor.body().expect("a cursor past every entry").metavars()
}
