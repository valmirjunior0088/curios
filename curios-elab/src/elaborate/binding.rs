use {
    super::{
        Fill, Misaligned, align, check_witness_domain, insert_implicit_argument,
        insert_witness_argument, method_type, stands_at,
    },
    crate::{
        BinderSite, Binding, Context, DomainScope, EmbeddingSite, ErasedSite, Error, Expectation,
        Mode, Occurrence, Opened, ParkedWork, Provenance, Restriction, SlotPositions, Turns,
        callee, check, check_is_sort, convert, elaborate, expect, expect_as, is_proof_in,
        metavar_origins, metavar_spines, mismatch, read_by_value, reduce_with,
        resolve_witness_goal, resolve_witness_goal_or, stuck_on_metavar, written_monad,
        written_place, zonk_solved_term_metas,
    },
    curios_common::{InfixOp, MethodForm, OperatorMethod, Plicity, Symbol, recurse},
    curios_core::{
        Advance, ArgumentSite, Bound, Build, CalleeId, Entry, Extent, Field, Free, Func, Global,
        HeadKey, Instance, Intrinsic, Let, MetavarId, Names, Nat, Probe, Proj, Rec, RecGroup,
        Subterm, Telescope, Term, WitnessKey, WitnessOrigin, WitnessRole, method_labels,
    },
    curios_num::{Floating, Integer, Rounding},
    curios_surface::{Bang, Lowered, LoweredInfix, LoweredNumLit, Node, Numeral, Transient, embed},
    std::collections::BTreeMap,
};

/// Elaborate a local `let` block. The bindings are a flat `Vec` in one node, so this loops over them — elaborating each binding's type/body, minting its binder, and defining it in a single frame — rather than recursing once per binding, which a long straight-line sequence of `let`s would overflow the stack with. The tail continues with one ordinary (recursive) `elaborate`, its depth bounded by how often `let` and `rec` alternate, not by chain length. Rebuilding is one `Term::let_block`, which closes the bindings back into a single flat `Let` in one pass. The whole block is one source term with one extent, stamped by `elaborate`'s wrapper — no per-binding extent bookkeeping.
pub fn elaborate_let(
    context: &mut Context,
    let_: &Let<Lowered>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    curios_tracing::profile!("binding::elaborate_let");
    // The type a `!` in this block reads its region off, where the block is checked: what a binding of the region's monad is an action of.
    let region = match &mode {
        Mode::Check(expected) => Some(expected.type_.clone()),
        Mode::Infer => None,
    };
    context.with_frame(|context| {
        let mut label_terms = Vec::<Lowered>::with_capacity(let_.bindings().len());
        let mut triples = Vec::<(Free, Term, Term)>::with_capacity(let_.bindings().len());
        let mut computes = Vec::<bool>::with_capacity(let_.bindings().len());

        for (index, binding) in let_.bindings().iter().enumerate() {
            let (type_, body) = {
                let refs = label_terms.iter().collect::<Vec<_>>();
                (
                    binding.type_().instantiate(&refs),
                    binding.value().instantiate(&refs),
                )
            };

            // A silent hole as the annotation is the lowering of a typeless local `let x = e`: infer the body's type instead of checking the body against the hole. This is what lets a lambda/tuple/atom body — which `check` against an unsolved hole would reject — be bound without an annotation. A written goal `let x : ? = e` is a bare metavariable too but not a hole (`MetavarOrigin` states the rule): it takes the annotation path below, as every other annotation site does, so the goal term is elaborated, solved by the check and reported by zonk. Otherwise check the body against the (possibly partial) annotation.
            let (type_elaborated, body_elaborated) = match &*type_ {
                Node::Core(Subterm::Metavar(metavar)) if metavar.is_hole() => {
                    let (body_elaborated, inferred) = elaborate(context, &body, Mode::Infer)?;
                    (inferred, body_elaborated)
                }
                // The body is checked against — and the binder assumed at — the *rebuilt* annotation: insertion saturates applications during elaboration, and a lowered (under-applied) type reaching the reducer would open a telescope at the wrong arity.
                _ => {
                    let type_elaborated = check_is_sort(context, &type_)?.0;
                    let body_elaborated = check(context, &body, type_elaborated.clone())?;
                    (type_elaborated, body_elaborated)
                }
            };
            let written = let_.tail().label(index);
            let label = context.fresh_from(written);
            let place = written_place(written);
            let binding = context.site_binding(place, region.as_ref());
            context.open_site(place, &type_elaborated, binding);

            // Define the binding with the *rebuilt* body so the tail's type-level evaluation does not reduce through the lowered (under-applied) original, its committed solutions substituted: a solved metavariable left in it stands over a spine of every binding before it, which each reduction through the definition would read again, a chain of definitions paying its length at every link. The type stays as written, since what a tail's unification solves from it is spelled as it is.
            let body_elaborated = zonk_solved_term_metas(context, &body_elaborated);
            // A value the program computes before the tail is one wherever a proof reads it, a later binding's value among them, so it is marked where it is bound, as the certifier marks it. A `let` inside a proof is read with the proof it stands in, whose position holds the binding itself.
            let computed = binds_a_value(context, &type_elaborated);
            match computed {
                true => context.define_computed(&label, &type_elaborated, &body_elaborated),
                false => context.define_assuming(&label, &type_elaborated, &body_elaborated, None),
            }

            label_terms.push(Lowered::free_var(&label));
            triples.push((label, type_elaborated, body_elaborated));
            computes.push(computed);
        }

        // Propagate `mode` into the tail: a `Check(expected)` turnaround happens where the bindings are in scope; `expected` comes from the outer scope and does not mention them, so comparing inside the frame is sound.
        let tail = let_.tail().open(&label_terms.iter().collect::<Vec<_>>());
        let (tail_elaborated, tail_type) = elaborate(context, &tail, mode)?;
        let tail_type = reduce_with(context, &tail_type)?;
        let values = triples
            .iter()
            .map(|(label, _, value)| (*label, value.clone()))
            .collect::<Vec<_>>();
        let tail_type = leaving(context, tail_type, &values);
        // What the block recorded names a binding by its label, which says nothing of what it stands for: the obligations read it as its value while the block stands, a type by value, and a proof as it reads a position, but for a value the program computes before the tail, which stands for one by its name, in the tail and in a later binding's value alike ([`Context::recorded`]).
        for ((label, ..), computed) in triples.iter().zip(&computes) {
            let local = Term::free_var(label);
            let by_value = context.by_value(&local);
            let in_proof = (!computed).then(|| context.recorded(&local));
            context.record_label(*label, by_value, in_proof);
        }

        // Materialized before the block closes, as a group is: a committed solution substituted here is captured in its own size, where its occurrence would have the capture walk a spine as long as the scope it was born in. Tolerant, so what is not yet committed waits for the final zonk.
        let triples = triples
            .into_iter()
            .map(|(label, type_, value)| {
                (
                    label,
                    zonk_solved_term_metas(context, &type_),
                    zonk_solved_term_metas(context, &value),
                )
            })
            .collect::<Vec<_>>();
        let tail_elaborated = zonk_solved_term_metas(context, &tail_elaborated);

        // In one pass rather than merged a binding at a time: re-closing every later binding at each earlier one would be quadratic in the block's length, and cubic with the spines a binding not yet materialized carries.
        Ok((Term::let_block(triples, tail_elaborated), tail_type))
    })
}

/// Whether a `let` at `type_` binds a value the program computes before its tail: neither a proof nor a type, which erasure deletes, nor a function, whose applications may not return. A type reduction refuses, or one not yet solved, answers no, and the local is read by value.
fn binds_a_value(context: &mut Context, type_: &Term) -> bool {
    let Ok(reduced) = reduce_with(context, type_) else {
        return false;
    };
    !matches!(
        &*reduced,
        Subterm::FuncType(_) | Subterm::Sort(_) | Subterm::Metavar(_)
    ) && matches!(
        is_proof_in(context, &mut Opened::default(), type_),
        Ok(false)
    )
}

/// Elaborate a local `rec` group and its tail. The group's mutually-recursive bindings are one node, so this handles them at once; the tail recurses through one ordinary `elaborate`, bounded by `let`/`rec` alternation.
pub fn elaborate_rec(
    context: &mut Context,
    rec: &Rec<Lowered>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    // What a member's site is classed against, as a `let`'s binder's is ([`elaborate_let`]).
    let region = match &mode {
        Mode::Check(expected) => Some(expected.type_.clone()),
        Mode::Infer => None,
    };
    context.with_frame(|context| {
        let group = rec.group();
        // Each member from its label, as every walk of written binders opens one, so a read of it answers the binder it reads.
        let labels = rec
            .tail()
            .label_iter()
            .map(|label| context.fresh_from(label))
            .collect::<Vec<_>>();

        let label_terms = labels.iter().map(Lowered::free_var).collect::<Vec<_>>();
        let label_refs = label_terms.iter().collect::<Vec<_>>();

        let items = group
            .iter()
            .map(|member| {
                (
                    member.type_.open(&label_refs),
                    member.body.open(&label_refs),
                )
            })
            .collect::<Vec<_>>();

        // In scope from its own signature on, at the type it elaborated to, as `elaborate_module_rec` brings a member in: a signature reads the members written before it.
        let mut types_elaborated = Vec::with_capacity(items.len());
        for (index, (label, (type_, _))) in labels.iter().zip(&items).enumerate() {
            let type_ = check_is_sort(context, type_)?.0;
            context.assume(label, &type_);
            let place = written_place(rec.tail().label(index));
            let binding = context.site_binding(place, region.as_ref());
            context.open_site(place, &type_, binding);
            types_elaborated.push(type_);
        }

        // A group is read through its slots while its bodies are checked, as the certifier's `check_group` reads one: each member's name is defined as its protected slot, the type a body is checked at and a member is assumed at reads the group through the slots, and a slot reads through once its member's turn finds it known to terminate (`Turns`). A reading of a member not yet known parks on its slot, and one of a member withheld waits for good.
        let mut slots = Vec::with_capacity(items.len());
        let mut through = Vec::with_capacity(items.len());
        for (label, type_) in labels.iter().zip(&types_elaborated) {
            let (id, slot) = context.fresh_rec_slot(label, type_.clone());
            context.define(label, &slot, None);
            slots.push(id);
            through.push((*label, slot));
        }
        let read = types_elaborated
            .iter()
            .map(|type_| type_.substitute(&through))
            .collect::<Vec<_>>();
        for (label, type_) in labels.iter().zip(&read) {
            context.reassume(label, type_);
        }
        // Named by the hints the program wrote, not by the gensyms elaboration minted for them.
        let names = rec
            .tail()
            .hint_iter()
            .map(|hint| hint.unwrap_or("_").to_string())
            .collect::<Vec<_>>();
        let site = |members: &[usize]| {
            ErasedSite::LocallyRecursive(
                members
                    .iter()
                    .filter_map(|member| names.get(*member).cloned())
                    .collect(),
            )
        };
        let mut turns = Turns::new(labels.clone(), types_elaborated.clone(), slots.clone());

        let mut bodies_elaborated = Vec::with_capacity(items.len());
        for (index, (((_, body), type_), slot)) in items.iter().zip(&read).zip(slots).enumerate() {
            let body = check(context, body, type_.clone())?;
            turns.take(context, index, &body, &site)?;
            context.fill_rec_slot(slot, body.substitute(&through));
            bodies_elaborated.push(body);
        }
        context.retry_parked()?;
        // Before the members are defined and the tail elaborated: a local `let Bad: Type = (Bad) -> False;` unfolds without end at its first use, which is in that tail.
        let known = turns.close(context, &site)?;

        // Materialize before the group closes, as `elaborate_module_rec` does for the same reason: `Term::rec` captures the member names, so anything a committed solution still spells as a slot must become that name *here*, while the capture below can still bind it. Substituting afterwards would insert a name whose binder the capture had already consumed and whose frame has popped. Tolerant on purpose — it fixes only what is committed and leaves the rest for the final zonk, so materializing early can lose nothing.
        let types_elaborated = types_elaborated
            .iter()
            .map(|type_| zonk_solved_term_metas(context, type_))
            .collect::<Vec<_>>();
        let bodies_elaborated = bodies_elaborated
            .iter()
            .map(|body| zonk_solved_term_metas(context, body))
            .collect::<Vec<_>>();

        let triples = labels
            .iter()
            .cloned()
            .zip(types_elaborated.iter().cloned())
            .zip(bodies_elaborated.iter().cloned())
            .map(|((label, type_), body)| (label, type_, body))
            .collect::<Vec<_>>();

        let group = RecGroup::closing(triples.clone());
        // A member is read in the tail as the group's bodies read it, as the certifier reads it (`curios-cert`'s `infer`, its `Rec` arm): one known to terminate as its selection out of the members known to terminate, which of a group that descends is its projection out of the group, and one withheld as nothing, as an item's member filed `Unfounded` is past its item. Read as its projection, a member withheld unfolds a loop wherever the tail reduces a call of it, or of a member known that calls it. The withheld are defined first, since a selection names them and is read by value where it is defined.
        for (index, (label, type_)) in labels.iter().zip(&types_elaborated).enumerate() {
            context.reassume(label, type_);
            if !known[index] {
                context.define_withheld(label, &Term::rec_proj(group.clone(), index));
            }
        }
        let known_group = RecGroup::closing(
            triples
                .iter()
                .zip(&known)
                .filter(|(_, known)| **known)
                .map(|(triple, _)| triple.clone())
                .collect(),
        );
        let selections = known_group.members();
        for (label, selection) in labels
            .iter()
            .zip(&known)
            .filter(|(_, known)| **known)
            .map(|(label, _)| label)
            .zip(&selections)
        {
            context.define(label, selection, None);
        }

        let tail = rec.tail().open(&label_refs);
        let (tail_elaborated, tail_type) = elaborate(context, &tail, mode)?;
        let tail_type = reduce_with(context, &tail_type)?;
        // A member leaves the block as its projection out of the group, which needs nothing in scope.
        let values = labels
            .iter()
            .enumerate()
            .map(|(index, label)| (*label, Term::rec_proj(group.clone(), index)))
            .collect::<Vec<_>>();
        let tail_type = leaving(context, tail_type, &values);
        // What the tail recorded names a member by its label, a local that holds no group: the obligations read it as the member's projection out of the group, which encloses the group whether or not the member is withheld.
        for (label, value) in &values {
            context.record_label(*label, value.clone(), Some(value.clone()));
        }

        Ok((Term::rec(triples, tail_elaborated), tail_type))
    })
}

/// The type a block answers where it ends, from `type_`, its tail's. The block's frame leaves with what each label stands for, so the type names none of them: `values` pairs each label with what it stands for, in binding order. It is how the certifier types a `let`, which reads a term by value (`curios-cert`'s `Scope::by_value`).
///
/// A label the type itself names is read as its value, and so is one in the solution of a metavariable the type holds, which is read as that solution first. One in the spine of an unsolved metavariable is the argument a later solution is read through, which a problem parked in the block may still give: the metavariable is restricted to the binders that remain ([`Context::block_restriction`]). Whatever still names a label, a hole something else fills among it, is read by value where it stands, its spine with it.
fn leaving(context: &mut Context, type_: Term, values: &[(Free, Term)]) -> Term {
    if !type_.mentions_any(&Names::new(values.iter().map(|(label, _)| *label))) {
        return type_;
    }

    let mut type_ = zonk_solved_term_metas(context, &type_);
    while let Some((id, provenance, restriction)) = restriction_leaving(context, &type_, values) {
        context.restrict_metavar(id, provenance, restriction);
        type_ = zonk_solved_term_metas(context, &type_);
    }

    read_by_value(type_, values)
}

/// The oldest unsolved metavariable a block's end restricts ([`Context::block_restriction`]) among those `type_` holds with a label of `values` in their spine, and those the types of such hold, with the provenance its stand-in reports by and the plan. The oldest first, a metavariable's type holding only older ones; and through the types, where a label may stand that the block's type names nowhere else.
fn restriction_leaving(
    context: &Context,
    type_: &Term,
    values: &[(Free, Term)],
) -> Option<(MetavarId, Provenance, Restriction)> {
    if !context.names_in_unsolved_spine(type_, values) {
        return None;
    }

    let labels = Names::new(values.iter().map(|(label, _)| *label));
    let mut found = BTreeMap::new();
    let mut terms = vec![type_.clone()];
    while let Some(term) = terms.pop() {
        let origins = metavar_origins(&[&term]);
        for id in term.metavars().iter().copied() {
            if context.metavar_solution(id).is_some() || found.contains_key(&id) {
                continue;
            }
            let spines = metavar_spines(&term, id);
            let named = spines.iter().any(|spine| spine.mentions_any(&labels));
            let (true, Some(provenance), Some(entry)) =
                (named, origins.get(&id), context.metavar_entry(id))
            else {
                continue;
            };
            terms.push(zonk_solved_term_metas(context, entry.result()));
            found.insert(id, (provenance.clone(), spines));
        }
    }

    found.into_iter().find_map(|(id, (provenance, spines))| {
        let restriction = context.block_restriction(id, &provenance.0, &spines, values)?;
        Some((id, provenance, restriction))
    })
}

pub fn elaborate_func(
    context: &mut Context,
    func: &Func<Lowered>,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let telescope = &func.telescope;
    let plicities = func.plicities();

    match mode {
        Mode::Check(expected) => {
            elaborate_func_check(context, telescope, &plicities, term, expected)
        }
        Mode::Infer => elaborate_func_infer(context, telescope, &plicities, None),
    }
}

/// Park a whole *checking problem*: a checked-only introduction form met an expected type whose structure is still an unsolved metavariable — possibly pinned by a constraint parked moments ago. A fresh placeholder metavariable stands in the rebuilt tree; once the expected type's metas solve, the problem re-checks standing on the frames it holds and the placeholder is solved with the rebuilt term (the spine machinery splices it wherever the occurrence travelled).
pub fn park_checking(
    context: &mut Context,
    term: &Lowered,
    expected: &Expectation,
) -> Result<(Term, Term), Error> {
    let (placeholder, stand_in) = context.fresh_placeholder(expected.type_.clone(), term.extent());
    context.park(
        ParkedWork::Checking {
            term: term.clone(),
            expected: expected.clone(),
            placeholder,
        },
        term.clone(),
    );

    Ok((stand_in, expected.type_.clone()))
}

/// Resolve a polymorphic numeric literal ([`LoweredNumLit`]) to a concrete scalar intrinsic. In `Check` mode the expected type pins the choice. One still stuck on an unsolved metavariable that a term awaits parks the literal: what that term has yet to read may give the type, and where nothing does, the term's completion gives the numerals it awaits their shape default together ([`Context::complete`], [`numeral_default`]). Where no term awaits the type, and in `Infer` mode, the literal takes its shape default at once, so the next line reads a type. Decimal literals never reach here; they parse straight to `Flt`.
pub fn elaborate_num_lit(
    context: &mut Context,
    num_lit: &LoweredNumLit,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let int_type: Term = Subterm::Intrinsic(Intrinsic::IntType).into();
    let default_type = numeral_default(context, [num_lit]);

    let expected = match &mode {
        Mode::Check(expected) => expected,
        // Inferred, a numeral is the value its variant states at the carrier the variant names, which is its default: nothing is realized, so nothing can be refused.
        Mode::Infer => {
            return match num_lit {
                LoweredNumLit::Number(numeral) => {
                    Ok((Term::intrinsic(defaulted(numeral)), default_type))
                }
                LoweredNumLit::Character(character) => {
                    let value = character_value(context, *character);
                    elaborate(context, &value, mode)
                }
            };
        }
    };

    let reduced = reduce_with(context, &expected.type_)?;
    let target = match stuck_on_metavar(context, &reduced) {
        true => {
            // A type some term awaits may still be given by what that term has yet to read, so the numeral waits for it and takes its default with the others that term awaits ([`Context::complete`]). Parked at the spelling the solutions so far give, so that what it watches is what the type is stuck on.
            let spelled = zonk_solved_term_metas(context, &expected.type_);
            if context.awaits_any(&spelled) && context.may_park() {
                return park_checking(context, term, &expected.at(spelled));
            }
            // No term awaits the type, so nothing more is coming: the shape default, at once. The closing `expect` solves a bare metavariable to it, and parks the comparison with a type stuck on one.
            Term::unwrap_or_clone(default_type.clone())
        }
        false => Term::unwrap_or_clone(reduced),
    };

    let intrinsic = match (realize(num_lit, &target)?, num_lit) {
        (Some(intrinsic), _) => intrinsic,
        // A concrete expected type that is non-numeric — or `Nat` for a negative literal — has no realization: report against the literal's own shape, through the rendering every mismatch gets. Built from the raw expected term, the report would name the placeholder an operator's operand type arrives through rather than its solution: `"a" + 1` would refuse `1` against `?`.
        (None, LoweredNumLit::Number(numeral)) => {
            let inferred = if numeral.is_negative() {
                int_type
            } else {
                default_type
            };
            return Err(mismatch(context, term, &inferred, &expected.type_, None)
                .checked_as(expected.site.as_ref()));
        }
        // Everything else — the `Char` default, an expected `/std/Char`, an unsolved metavariable, or a genuine mismatch — is answered by the certified value itself: elaborating it infers the `Char` struct type, solves a waiting metavariable to it, and reports any mismatch against the type the literal has.
        (None, LoweredNumLit::Character(character)) => {
            let value = character_value(context, *character);
            return elaborate(context, &value, mode);
        }
    };
    let type_ = Term::from(target);
    expect_as(context, term, &type_, expected)?;

    Ok((Term::intrinsic(intrinsic), type_))
}

/// A numeral's value at the carrier its variant names, the default it takes inferred: an unsigned numeral's at `Nat`, a signed one's at `Int`.
fn defaulted(numeral: &Numeral) -> Intrinsic {
    match numeral {
        Numeral::Natural(natural) => Intrinsic::Nat(Nat::new(natural.clone())),
        Numeral::Integer(integer) => Intrinsic::Int(integer.clone()),
    }
}

/// What a literal realizes as at `carrier`: the carrier's value it spells, `None` where the carrier takes no literal of its kind, and a refusal where it spells a value past the carrier's range. The one table a literal term is realized by at its expected type and a literal pattern at its column's.
///
/// A numeral realizes at a `Nat` and a `Byte` unless it is negative, at a `Bool` as `0` or `1`, since a bit is a `Bool` in this language, and at an `Int` and a `Flt` with either sign; a character realizes as its code point at a `Nat`, a `Byte` and an `Int`.
pub fn realize(num_lit: &LoweredNumLit, carrier: &Subterm) -> Result<Option<Intrinsic>, Error> {
    Ok(Some(match num_lit {
        LoweredNumLit::Number(numeral) => match carrier {
            Subterm::Intrinsic(Intrinsic::NatType) if !numeral.is_negative() => {
                Intrinsic::Nat(Nat::new(numeral.magnitude()))
            }
            Subterm::Intrinsic(Intrinsic::ByteType) if !numeral.is_negative() => {
                let magnitude = numeral.magnitude();
                let Some(value) = u8::try_from(&magnitude).ok() else {
                    return Err(Error::ByteLiteralOutOfRange {
                        value: magnitude.to_string(),
                    });
                };
                Intrinsic::Byte(value)
            }
            Subterm::Intrinsic(Intrinsic::BoolType) => match realize_truth(num_lit)? {
                Some(value) => Intrinsic::Bool(value),
                None => return Ok(None),
            },
            Subterm::Intrinsic(Intrinsic::IntType) => Intrinsic::Int(match numeral {
                Numeral::Natural(natural) => Integer::from(natural.clone()),
                Numeral::Integer(integer) => integer.clone(),
            }),
            Subterm::Intrinsic(Intrinsic::FltType) => {
                // Rounded by the model, as the decimal literal in `curios-module` is, so what a numeral means as a binary64 is stated once in this repository. A magnitude past the largest finite value rounds to infinity, a value no literal can spell — refused like the `Byte` range above, never minted.
                let magnitude = numeral.magnitude();
                let value = Floating::of_natural(&magnitude, Rounding::TiesToEven);
                if !value.is_finite() {
                    return Err(Error::FltLiteralOutOfRange {
                        value: magnitude.to_string(),
                    });
                }
                Intrinsic::Flt(match numeral.is_negative() {
                    true => -value,
                    false => value,
                })
            }
            _ => return Ok(None),
        },
        LoweredNumLit::Character(character) => {
            let code = *character as u32;
            match carrier {
                Subterm::Intrinsic(Intrinsic::NatType) => Intrinsic::Nat(Nat::new(code)),
                // Refused as the character it is written as, which is what its reader wrote.
                Subterm::Intrinsic(Intrinsic::ByteType) => {
                    let Ok(value) = u8::try_from(code) else {
                        return Err(Error::ByteLiteralOutOfRange {
                            value: format!("{character:?}"),
                        });
                    };
                    Intrinsic::Byte(value)
                }
                Subterm::Intrinsic(Intrinsic::IntType) => Intrinsic::Int(Integer::from(code)),
                _ => return Ok(None),
            }
        }
    }))
}

/// The truth value a literal realizes as at a `Bool`: `0` and `1` its `false` and `true`, since a bit is a `Bool` in this language; `None` for a negative numeral and a character, which a `Bool` takes none of; and a refusal past `1`. What a literal term realizes as where a `Bool` is expected ([`realize`]) and what a literal pattern at a `Bool`'s column is a case of.
pub fn realize_truth(num_lit: &LoweredNumLit) -> Result<Option<bool>, Error> {
    let LoweredNumLit::Number(numeral) = num_lit else {
        return Ok(None);
    };
    if numeral.is_negative() {
        return Ok(None);
    }
    let magnitude = numeral.magnitude();

    match u8::try_from(&magnitude).ok() {
        Some(0) => Ok(Some(false)),
        Some(1) => Ok(Some(true)),
        _ => Err(Error::BoolLiteralOutOfRange {
            value: magnitude.to_string(),
        }),
    }
}

/// The certified `/std/Char` value a character literal denotes: the code point beside the one inhabitant of `True`. `Char`'s `Valid` is decided and a Rust `char` is already a Unicode scalar, so `qed` checks against `Valid(code)` by reduction — the compiler decides nothing about the code point.
fn character_value(context: &Context, character: char) -> Lowered {
    let syntax = context.syntax();
    let code = embed(&Term::intrinsic(Intrinsic::Nat(Nat::new(character as u32))));
    let valid = Lowered::apply(
        Lowered::written(Global::Authored(syntax.proof.true_qed.qualifier())),
        Vec::<Lowered>::new(),
    );
    Lowered::struct_(
        Global::Authored(syntax.character.character.qualifier()),
        Vec::<Lowered>::new(),
        [code, valid],
    )
}

/// The shape default numerals that wait on one type take together, a type each of them realizes at: `Int` where one is signed, since a written sign rules out `Nat`; `Nat` where one is an unsigned number; and the certified `/std/Char` only where every one is a character, a character realizing at `Nat` and `Int` as its code point. A numeral alone is the case of one.
pub fn numeral_default<'a>(
    context: &Context,
    literals: impl IntoIterator<Item = &'a LoweredNumLit>,
) -> Term {
    let (mut signed, mut number) = (false, false);
    for literal in literals {
        match literal {
            LoweredNumLit::Number(numeral) if numeral.is_signed() => signed = true,
            LoweredNumLit::Number(_) => number = true,
            LoweredNumLit::Character(_) => {}
        }
    }

    match (signed, number) {
        (true, _) => Term::intrinsic(Intrinsic::IntType),
        (false, true) => Term::intrinsic(Intrinsic::NatType),
        (false, false) => Term::struct_type(
            Global::Authored(context.syntax().character.character.qualifier()),
            Vec::<Term>::new(),
        ),
    }
}

/// The concept method an infix operator dispatches through, resolved against the concept's own declaration.
///
/// What the operator *returns* is read here rather than restated beside [`InfixOp`]: the method's type at the operand type `?T` comes out of the field telescope of the concept's record, so `eql(A, A) -> Bool` and `add(A, A) -> A` are told apart by what the concept declares and not by a Rust-side list of which operators yield `Bool`.
struct InfixMethod {
    /// The witness metavariable slot, filled by [`resolve_witness_goal`] once the operand type is pinned.
    slot: MetavarId,
    goal: Term,
    witness: Term,
    provenance: WitnessOrigin,
    /// The method's slot among the concept's fields: what the witness is projected by.
    field: Field,
    /// The method's type at `?T`, as a telescope: the two operand domains, any binder the declaration carries past them, each under its mark — so an inserted argument is filled by the convention its slot declares — and the codomain that is the operator's result type.
    signature: Telescope<Term>,
}

impl InfixMethod {
    /// Whether the method returns the concept parameter itself (`add(A, A) -> A`) rather than a fixed type (`eql(A, A) -> Bool`).
    ///
    /// Read from the terminal payload without opening the telescope: `operand_type` is a metavariable term and therefore closed, so it carries no bound variable an opening would have to substitute for, and comparing it to the codomain *under* the binders is exact. A codomain that genuinely mentions an operand binder can never equal it, and is classified as not returning the operand — the conservative answer, since all it forgoes is an early pin.
    fn returns_operand(&self, operand_type: &Term) -> bool {
        self.signature.terminal() == operand_type
    }

    /// The operator's arguments and result type: the two written operands, then one inserted argument for every binder the method declares past them.
    ///
    /// A concept method is not required to be exactly binary. `Div` states the domain its carrier's division is defined on and takes a proof of it, so `a / b` has a third slot to fill — filled here the way an omitted argument is filled at any other application, which is what routes it through the same discharge. Opening the telescope at two values regardless would panic on the arity the moment a declaration carried a third binder.
    ///
    /// Each argument comes back beside the mark its *slot* declares, not beside the mark its origin suggests. The rebuilt application is read by its marks again: the certifier holds each argument to the mark its slot declares, and the elaborator, where a term it built is embedded and elaborated again, counts written arguments against explicit slots, so an inserted proof passed off as explicit is refused by both. This is [`elaborate_func_check`]'s idempotence requirement on the application side.
    fn arguments(
        &self,
        context: &mut Context,
        op: InfixOp,
        left: &Term,
        right: &Term,
        origin: &Lowered,
    ) -> Result<(Vec<(Plicity, Term)>, Term), Error> {
        let mut cursor = self.signature.cursor();
        let mut positions = SlotPositions::default();
        let mut arguments = Vec::new();

        for operand in [left, right] {
            let plicity = cursor
                .entry()
                .expect("an operator concept declares its method over both operands")
                .mark;
            positions.next(plicity);
            arguments.push((plicity, operand.clone()));
            cursor.advance(operand.clone());
        }

        while let Some(Entry {
            mark: plicity,
            domain,
            ..
        }) = cursor.entry()
        {
            let position = positions.next(plicity);
            let filled = match plicity {
                Plicity::Implicit => insert_implicit_argument(
                    context,
                    &domain,
                    None,
                    &CalleeId::Operator(op),
                    origin,
                    position,
                )?,
                Plicity::Witness => insert_witness_argument(
                    context,
                    &domain,
                    &CalleeId::Operator(op),
                    origin,
                    position,
                    true,
                    None,
                )?,
                // An operator writes its two operands and nothing more, so a plain parameter past them has no argument: the method is called with too few, as a call written out would be.
                Plicity::Explicit => {
                    let plain = self
                        .signature
                        .marks()
                        .into_iter()
                        .filter(|mark| *mark == Plicity::Explicit)
                        .count();
                    return Err(Error::wrong_number_of_arguments(plain, 2)
                        .of_callee(callee(context, &CalleeId::Operator(op)))
                        .at_opt(origin.extent()));
                }
            };
            cursor.advance(filled.clone());
            arguments.push((plicity, filled));
        }

        let terminal = cursor.body().expect("a cursor past every entry");
        Ok((arguments, terminal))
    }
}

/// Resolve the concept method an infix operator dispatches through, and mint its witness goal.
///
/// `None` when the concept has no registry entry — an exotic embedding that elaborates without the embedded prelude, where the operator has nothing to dispatch through. The caller reports that once the operands are elaborated, so the diagnostic still names a reduced operand type.
///
/// Minting the witness metavar here, before the operands are elaborated, is what lets the method's declared type decide whether an expected result type may pin `?T`; the witness *attempt* still waits until the operands have pinned it.
fn infix_method(
    context: &mut Context,
    op: InfixOp,
    concept_name: &Global,
    field_name: &str,
    operand_type: &Term,
    term: &Lowered,
) -> Result<Option<InfixMethod>, Error> {
    // A concept's labels and scheme are its record's.
    if context.concept(concept_name).is_none() {
        return Ok(None);
    }
    let Some(struct_decl) = context.struct_decl(concept_name).cloned() else {
        return Ok(None);
    };

    // Projection is positional over the *instantiated* field telescope (`Structure::fields_at` peels the leading parameter binders, exactly as `elaborate_proj` resolves a label), so the method's position among the concept's fields is the index — no parameter offset.
    let index = method_labels(&struct_decl)
        .iter()
        .position(|field| *field == field_name)
        .expect("the operator concepts declare their table fields");

    // Mint the witness goal exactly like an omitted `use` argument.
    let occurrence = Occurrence {
        instantiated: *concept_name,
        extent: term.extent(),
    };
    let (_, universes) =
        context.instantiate_universe_bound(&struct_decl.universe_context, &(), occurrence)?;
    let goal = Term::struct_type_at(*concept_name, universes.clone(), vec![operand_type.clone()]);
    let provenance = WitnessOrigin {
        func: CalleeId::Operator(op),
        role: Some(WitnessRole::Implementation(Symbol::new(field_name))),
    };
    let (slot, witness) =
        context.fresh_witness_metavar(goal.clone(), term.extent(), provenance.clone());

    // The method's type at `?T`, read out of the concept's record through the one operation that answers this — opened at the goal's own universes and parameter, so this and `elaborate_proj` agree by construction rather than by two derivations staying in step.
    let arity = struct_decl
        .universe_context
        .read_at(&struct_decl.arity, &universes)?;
    let field = Field::Struct(*concept_name, index);
    let method_type = arity
        .open(&[operand_type])
        .field_type_from(&witness, &field)
        .expect("a concept's own field index is in range");
    let Subterm::FuncType(method_func_type) = &*method_type else {
        panic!("an operator concept declares its method as an arrow");
    };
    Ok(Some(InfixMethod {
        slot,
        goal,
        witness,
        provenance,
        field,
        signature: method_func_type.telescope.clone(),
    }))
}

/// Desugar a postfix `!` sequencing site ([`Bang`]) into its `/std/ops/Monad/bind` application and elaborate the result. The region's monad is read from the expected type and never inferred from the action — the discipline Lean's do-elaborator enforces with `tryPostponeIfNoneOrMVar` and `extractBind`: a bang whose region type is still an unsolved metavariable parks as a whole checking problem and re-runs when it lands, and one in an inference position is refused, because sequencing has no monad until the region names one. The discipline is structural, not a matter of unification order: the wrapper is handed the region's monad as its `@M` (see [`region_monad`]), so every action is checked against `M(A)` with `M` the region's, and an action of another monad is reported at its own `!`. The rebuilt application takes the node's own extent, so diagnostics keep anchoring at the written `!`.
pub fn elaborate_bang(
    context: &mut Context,
    bang: &Bang,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    if !context.sequences() {
        return Err(Error::bang_outside_a_function().at_opt(term.extent()));
    }
    let Mode::Check(expected) = &mode else {
        return Err(Error::bang_region_undetermined().at_opt(term.extent()));
    };

    // Strict postponement: a region whose monad is not yet rigid parks the whole bang and re-checks when the expected type's metavariables solve; the drain reports the region as undetermined if they never do.
    let region = reduce_with(context, &expected.type_)?;
    if region_flex(context, &region) {
        return park_checking(context, term, expected);
    }

    // Auto-lift, decided before anything elaborates by reading declared shapes: both monads keyable and different means the action is wrapped in `/std/ops/Monad/Lift`'s `lift`, whose `use` slot resolves the declared embedding — or reports the missing edge. An unreadable action stays unwrapped and keeps the ordinary mismatch; the explicit `lift(action)` spelling always remains.
    let region_shape = monad_shape(context, &region)?;
    let action_shape = action_result_shape(context, &bang.action)?;
    let action = match (region_shape, action_shape) {
        (Some(region_shape), Some(action_shape)) if region_shape.embeds(&action_shape) => {
            let wrapped = lift_wrapped(context, &bang.action, term.extent());
            note_embedding_site(context, &wrapped, &bang.action, &expected.type_, true);
            wrapped
        }
        _ => bang.action.clone(),
    };

    // The bind's monad is the region's, supplied before any action is checked. Left to the bind call's own inference, `M` is pinned by whichever side unifies first — the action's type, since arguments elaborate before the result meets the expected type — so an action of another monad the oracle could not read would fix the region to *its* monad, and the mismatch would surface at the outermost `!` of the region, against an action that was never wrong.
    //
    // **Whether the region is a monad at all is decided here, not left to the wrapper.** The region is already reduced and not flex, so its head is a former, a variable or an atom; a variable-headed region — `M(Nat)` under a `use Monad(M)` premise — is exactly what the imitation solves. `None` therefore means the head applies to nothing and `?M(?B)` can never meet it; a monad read and no witness of it means nothing to sequence through. Left to the wrapper, either would be reported against a premise of a call the author never wrote. Deciding both here changes no acceptance, only what the reader is told.
    let Some(monad) = region_monad(context, &region, term.extent())? else {
        return Err(Error::bang_region_not_a_monad(region).at_opt(term.extent()));
    };
    let witness = sequencing_witness(context, &monad, region, term)?;
    let bind = context.syntax().monad.bind;
    // The call is read as one written out: the monad and the witness found for it stand in it as the terms they are.
    let head = Lowered::registered_method(bind);
    let arguments = [(Plicity::Implicit, embed(&monad))]
        .into_iter()
        .chain(witness.map(|witness| (Plicity::Witness, embed(&witness))))
        .chain([
            (Plicity::Explicit, action),
            (Plicity::Explicit, bang.continuation.clone()),
        ]);
    let app = Lowered::apply_marked(head, arguments);
    let app = match term.extent() {
        Some(extent) => Lowered::placed(extent, app),
        None => app,
    };
    let bound = CalleeId::Method {
        concept: Global::Authored(bind.concept.qualifier()),
        field: bind.field.to_string(),
    };
    elaborate(context, &app, mode).map_err(|error| said_of_the_bang(error, &bound))
}

/// `error`, raised by the call of `bind` a `!` is elaborated through, as the `!` the reader wrote says it: the action it runs is checked as that call's first argument, a call no reader wrote, so the site naming it is left out and the action stands where it was written.
fn said_of_the_bang(error: Error, bind: &CalleeId) -> Error {
    match error {
        Error::CheckedAs { site, error }
            if site.callee == *bind && site.plicity == Plicity::Explicit && site.position == 0 =>
        {
            *error
        }
        Error::Located { extent, error } => Error::Located {
            extent,
            error: Box::new(said_of_the_bang(*error, bind)),
        },
        Error::InScope { scope, error } => Error::InScope {
            scope,
            error: Box::new(said_of_the_bang(*error, bind)),
        },
        error => error,
    }
}

/// The `Monad` witness a `!` sequences through, resolved where the `!` stands, as an operator resolves the witness it dispatches through ([`infix_method`]): a region whose monad has none is refused as a region that is no monad. `None` where the registry names no `Monad` concept — an embedding elaborating without the prelude — and the wrapper then asks for the witness itself.
fn sequencing_witness(
    context: &mut Context,
    monad: &Term,
    region: Term,
    term: &Lowered,
) -> Result<Option<Term>, Error> {
    let bind = context.syntax().monad.bind;
    let concept_name = Global::Authored(bind.concept.qualifier());
    // A concept's scheme is its record's.
    if context.concept(&concept_name).is_none() {
        return Ok(None);
    }
    let Some(record) = context.struct_decl(&concept_name).cloned() else {
        return Ok(None);
    };
    let occurrence = Occurrence {
        instantiated: concept_name,
        extent: term.extent(),
    };
    let (_, universes) =
        context.instantiate_universe_bound(&record.universe_context, &(), occurrence)?;
    let goal = Term::struct_type_at(concept_name, universes, vec![monad.clone()]);
    let provenance = WitnessOrigin {
        func: CalleeId::Method {
            concept: concept_name,
            field: bind.field.to_string(),
        },
        role: Some(WitnessRole::Premise(1)),
    };
    let (slot, witness) =
        context.fresh_witness_metavar(goal.clone(), term.extent(), provenance.clone());
    resolve_witness_goal_or(context, slot, &goal, provenance, term, |_, _| {
        Error::bang_region_not_a_monad(region)
    })?;

    Ok(Some(witness))
}

/// The region's monad as a term — `λx. T(c̄, x)` for a region `T(c̄, v)` — read by unifying `?M(?B)` with the region: the flex-apply imitation commits the right-biased partial application, exactly the solution the bind call's own instantiation reaches, and the pairwise equation solves `?B` to the region's value slot. The imitation is asked for ([`Context::imitating`]), where a call's waits for its term to complete: the region is the `!`'s expectation, and no part read later says what its monad is. `None` where the imitation does not apply — a region whose head is no nominal or intrinsic former — and the bind call then infers the monad itself.
fn region_monad(
    context: &mut Context,
    region: &Term,
    extent: Option<Extent>,
) -> Result<Option<Term>, Error> {
    let sort = context.universes_mut().fresh_sort();
    let binder = context.fresh(None);
    let former = Term::func_type([(binder, sort.clone())], sort.clone());
    let monad = context.fresh_hole_metavar(former, extent);
    let value = context.fresh_hole_metavar(sort.clone(), extent);
    let applied = Term::apply(monad.clone(), [value]);
    // The imitation is a probe: a conversion that fails for any reason but the budget falls back to the abstraction.
    let imitated = context
        .imitating(|context| convert(context, &sort, &applied, region))
        .probed()
        .map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::convert_exhausted(applied.clone(), region.clone(), refusal)
            })
        })?;
    match imitated {
        Some(true) => Ok(Some(monad)),
        _ => abstracted_monad(context, region, &sort),
    }
}

/// The region's monad read off the application directly, by abstracting its final argument — the fallback for a region whose *value slot* is still unsolved.
///
/// **Which is not the same as a region with no monad, and reporting it as one would refuse a program the language accepts.** A lambda handed to `File/with` checks against `(File) -> Try(Io, Io/Error, A)` with `A` the caller's implicit, so its region is `Try(Io, Io/Error, ?)`: head rigid, both context arguments rigid, only the slot the `!` itself will solve still open. Asking [`convert`](convert()) for it leaves both the abstracted slot and the argument flexible and it declines, so `Try(Io, Io/Error, ?), which is no monad` would be reported at the `!` — while annotating the enclosing type, which changes nothing about the monad, makes the same program compile.
///
/// The rule is the one `documentation/language.md` already states for witness resolution — "an under-applied shape such as `M(A) = State(S, Nat)` infers `M` right-biasedly, as `(A) => State(S, A)`: the final argument is the abstracted one". This applies it where conversion could not guess it.
///
/// Reached only after conversion has failed, so it turns refusals into readings and never changes a region that already elaborates. The head must be keyable — [`monad_shape`]'s own condition — so a flexible or computed head still declines here rather than abstracting something that names no monad; whether what is abstracted *is* a monad stays witness resolution's answer, reported as the missing `Monad` witness it is.
fn abstracted_monad(
    context: &mut Context,
    region: &Term,
    sort: &Term,
) -> Result<Option<Term>, Error> {
    if monad_shape(context, region)?.is_none() {
        return Ok(None);
    }
    let binder = context.fresh(None);
    let slot = Term::free_var(&binder);

    // The value slot is the last *parameter*, which is where [`monad_shape`] reads the context arguments from too — so the two agree about which argument a right-biased abstraction takes, by reading the same field.
    let body = match &**region {
        Subterm::StructType(struct_type) => {
            let mut struct_type = struct_type.clone();
            let Some(last) = struct_type.params.last_mut() else {
                return Ok(None);
            };
            *last = slot;
            Term::from(Subterm::StructType(struct_type))
        }
        Subterm::InductType(induct_type) => {
            let mut induct_type = induct_type.clone();
            let Some(last) = induct_type.params.last_mut() else {
                return Ok(None);
            };
            *last = slot;
            Term::from(Subterm::InductType(induct_type))
        }
        // The intrinsic formers a monad is declared at take their value as their one parameter: `Io(?)`, the region of a `match` sequenced whole, is `(x) => Io(x)` as `Try(Io, E, ?)` is `(x) => Try(Io, E, x)`.
        Subterm::Intrinsic(Intrinsic::IoType(_)) => Term::intrinsic(Intrinsic::IoType(slot)),
        Subterm::Intrinsic(Intrinsic::ListType(_)) => Term::intrinsic(Intrinsic::ListType(slot)),
        _ => return Ok(None),
    };

    Ok(Some(Term::func_marked(
        [(Plicity::Explicit, binder, sort.clone())],
        body,
    )))
}

/// `action` wrapped in `/std/ops/Monad/Lift`'s `lift`, whose `use` slot resolves the declared embedding into the region or reports the missing edge; the wrapper takes the action's own extent, or `fallback`, so the report anchors where the action was written.
fn lift_wrapped(context: &Context, action: &Lowered, fallback: Option<Extent>) -> Lowered {
    let lift = Lowered::registered_method(context.syntax().lift.lift);
    let wrapped = Lowered::apply(lift, vec![action.clone()]);
    match action.extent().or(fallback) {
        Some(extent) => Lowered::placed(extent, wrapped),
        None => wrapped,
    }
}

/// Record what an auto-lift names as written, for the report on a missing embedding — see [`EmbeddingSite`]. A region that applies no name records no spelling of its own, a nominal region, `Job(A)`, being spelled by its reduced form already, and the site is recorded all the same, for what it ran the action for.
fn note_embedding_site(
    context: &mut Context,
    wrapped: &Lowered,
    action: &Lowered,
    region: &Term,
    sequenced: bool,
) {
    let Some(extent) = wrapped.extent() else {
        return;
    };
    context.note_embedding_site(
        extent,
        EmbeddingSite {
            action: action.clone(),
            region: written_monad(region),
            sequenced,
        },
    );
}

/// Auto-lift on a checked tail, the region-end twin of [`elaborate_bang`]'s wrap: a term whose named head is declared in a monad other than the region's, checked where the region's monad is rigid, is wrapped in `lift` before it elaborates, so the declared edge carries it or the missing edge is reported — `Some(wrapped)` to elaborate in the tail's place. It fires only where both heads are registered monads, so a mismatch between two data types stays the ordinary mismatch, and it abstains exactly where the `!` oracle does: a flexible region, an unreadable head, or equal keys. The monad gate is read before the head, since most checked nodes sit under a data type and settle on one table lookup.
pub fn lift_on_check(
    context: &mut Context,
    term: &Lowered,
    expected: &Term,
) -> Result<Option<Lowered>, Error> {
    if !matches!(
        &**term,
        Node::Core(Subterm::Var(_) | Subterm::Apply(_))
            | Node::Transient(Transient::Name(_) | Transient::Method(_))
    ) {
        return Ok(None);
    }
    let region = reduce_with(context, expected)?;
    if region_flex(context, &region) {
        return Ok(None);
    }
    let Some(region_shape) = monad_shape(context, &region)? else {
        return Ok(None);
    };
    if !is_monad(context, &region_shape.head) {
        return Ok(None);
    }
    let Some(action_shape) = action_result_shape(context, term)? else {
        return Ok(None);
    };
    if !region_shape.embeds(&action_shape) || !is_monad(context, &action_shape.head) {
        return Ok(None);
    }
    let wrapped = lift_wrapped(context, term, None);
    note_embedding_site(context, &wrapped, term, expected, false);
    Ok(Some(wrapped))
}

/// What identifies a monad for the lift oracle: the rigid head, and the keys of the application's *context* arguments — every argument but the last, which is the slot a right-biased partial application abstracts and so the value slot, free to differ between an action and its region. A context argument that keys on nothing, a binder the action's own telescope will solve above all, is `None` and compatible with anything.
pub struct MonadShape {
    pub head: HeadKey,
    pub context: Vec<Option<HeadKey>>,
}

/// The shape of a weak-head-normal monad application, or `None` where its head is not keyable. Each context argument is read as a [`Probe`].
pub fn monad_shape(context: &mut Context, whnf: &Term) -> Result<Option<MonadShape>, Error> {
    let Some(head) = HeadKey::of_whnf(whnf) else {
        return Ok(None);
    };
    let params: &[Term] = match &**whnf {
        Subterm::StructType(struct_type) => &struct_type.params,
        Subterm::InductType(induct_type) => &induct_type.params,
        _ => &[],
    };
    let context_args = params.split_last().map_or(&[][..], |(_, context)| context);
    let keys = context_keys(context, context_args)?;

    Ok(Some(MonadShape {
        head,
        context: keys,
    }))
}

/// The key each context argument reads as, a [`Probe`] each: `None` for one with no reading or no key.
fn context_keys(context: &mut Context, args: &[Term]) -> Result<Vec<Option<HeadKey>>, Error> {
    let mut keys = Vec::with_capacity(args.len());
    for arg in args {
        let reduced = reduce_with(context, arg).probed()?;
        keys.push(reduced.and_then(|whnf| HeadKey::of_whnf(&whnf)));
    }
    Ok(keys)
}

impl MonadShape {
    /// Whether an action of shape `action` belongs to another monad than a region of this shape, so that sequencing it needs an embedding: a different head, or a context argument both sides key and key differently — `Try(Io, E)` beside `Try(State(S), E)`, which share a head and are two monads. Two shapes that agree wherever both are known are one monad as far as the oracle can read, and unification settles the rest.
    pub fn embeds(&self, action: &MonadShape) -> bool {
        self.head != action.head
            || self
                .context
                .iter()
                .zip(&action.context)
                .any(|pair| matches!(pair, (Some(here), Some(there)) if here != there))
    }
}

/// Whether a `Monad` witness is declared under `key`, elaborated or not — the concept the registry's bind is a method of. Asked of every witness the unit declares, so where the witness is written does not decide whether an action is embedded.
pub fn is_monad(context: &Context, key: &HeadKey) -> bool {
    let monad = Global::Authored(context.syntax().monad.bind.concept.qualifier());
    context.witness_declared(&monad, &WitnessKey::from([key.clone()]))
}

/// Whether the region's weak-head form is still headed by an unsolved metavariable — including a stuck application of one, the higher-kinded case.
pub fn region_flex(context: &Context, whnf: &Term) -> bool {
    match &**whnf {
        Subterm::Metavar(metavar) => context.metavar_solution(metavar.id).is_none(),
        Subterm::Apply(apply) => region_flex(context, &apply.head),
        _ => false,
    }
}

/// The action's monad head, read without elaborating: peel the explicit application spine to a named head, read the head's *declared* type from the assumption store, and key the syntactic result behind its telescope. `None` on anything unreadable — an unnamed or computed head, a spine whose explicit-argument count differs from the declared telescope's, a result computed from an argument that is not [`settled`] — so the oracle never wraps on a guess: reads only, no elaboration, and a wrong abstention costs a message, never a solution.
fn action_result_shape(
    context: &mut Context,
    action: &Lowered,
) -> Result<Option<MonadShape>, Error> {
    let mut head = action;
    let mut explicit: Vec<Lowered> = Vec::new();
    loop {
        match &**head {
            // The spine is peeled from the outside in, so an inner application's arguments go before the ones already collected.
            Node::Core(Subterm::Apply(apply)) => {
                let mut here: Vec<Lowered> = apply
                    .params()
                    .zip(apply.plicities())
                    .filter(|(_, plicity)| matches!(plicity, Plicity::Explicit))
                    .map(|(argument, _)| argument.clone())
                    .collect();
                here.append(&mut explicit);
                explicit = here;
                head = &apply.head;
            }
            Node::Core(Subterm::Var(var)) => {
                let Some(declared) = var
                    .as_free()
                    .and_then(|name| context.assumption(name))
                    .cloned()
                else {
                    return Ok(None);
                };
                return declared_result_shape(context, &declared, &explicit);
            }
            Node::Transient(Transient::Name(name))
            | Node::Core(Subterm::Instance(Instance { name, .. })) => {
                let Some(declared) = context.written_assumption(name).cloned() else {
                    return Ok(None);
                };
                return declared_result_shape(context, &declared, &explicit);
            }
            Node::Transient(Transient::Method(method)) => {
                let Some(declared) = method_type(context, method) else {
                    return Ok(None);
                };
                return declared_result_shape(context, &declared, &explicit);
            }
            _ => return Ok(None),
        }
    }
}

/// The [`MonadShape`] of `declared`'s result when the explicit arguments `args` saturate it exactly; `None` otherwise. The telescope is opened on the way to the result at each explicit argument that is [`settled`] and with a fresh free everywhere else, so a result computed from a literal argument reduces to the call's own, and a *dependent* result — `Io(Box(T))`, `Io(Future(A))` — keys on its head like any other: the head is rigid whatever the binder, and a result actually *headed* by a binder (`M(Nat)` under `(M: (Type) -> Type, …)`), or carrying one in a *context* argument (`Try(M, E, A)` under the same telescope), keys that binder by the argument that fixes it (see [`binder_key`]), and one no argument fixes keys on nothing there and is compatible with any region. The result takes one weak-head reduction before keying, because a declared type keeps its nominal spelling (`Io({})` is stored as the `/sys/Io/Io` application, aliases as their own names); the reduction is the same read `resolve`'s `node_type` performs on assumption-derived types, and a [`Probe`]: a type with no reading abstains, and a wrong abstention still costs a message, never a solution.
fn declared_result_shape(
    context: &mut Context,
    declared: &Term,
    args: &[Lowered],
) -> Result<Option<MonadShape>, Error> {
    // The declared type is peeled arrow by arrow until the spine's arguments are spent, each arrow's explicit binders opened at their arguments as far as those are settled: a concept method wrapper is curried — `(@S: Type, use w: Read(S)) -> (S, Nat) -> Io(Chunk)` — so its explicit binders sit behind an arrow of hidden ones. An arrow with more explicit binders than arguments remain is a partial application, which is a function and not an action, and abstains. A zero-argument action (`Io/yield`) has the carrier itself as its declared type.
    let Some(mut whnf) = reduce_with(context, declared).probed()? else {
        return Ok(None);
    };
    let mut remaining = args;
    let mut explicit_binders = Vec::new();
    while let Subterm::FuncType(func_type) = &*whnf {
        let plicities = func_type.plicities().to_vec();
        let explicit_count = plicities
            .iter()
            .filter(|plicity| matches!(plicity, Plicity::Explicit))
            .count();
        if explicit_count > remaining.len() {
            return Ok(None);
        }
        let (here, after) = remaining.split_at(explicit_count);
        remaining = after;
        let mut here = here.iter();
        let mut cursor = func_type.telescope.cursor();
        while let Some(Entry {
            domain: binder_type,
            ..
        }) = cursor.entry()
        {
            let explicit = matches!(plicities.get(cursor.args().len()), Some(Plicity::Explicit));
            // A settled argument is read in, so a result computed from it — `Fmt/print`'s from its format string — reduces to what the call answers; any other stands as a fresh binder.
            let read = match explicit.then(|| here.next()).flatten() {
                Some(arg) => settled(context, arg)?,
                None => None,
            };
            match read {
                Some(arg) => cursor.advance(arg),
                None => {
                    cursor.advance_fresh(|hint| context.fresh(hint));
                }
            }
            if explicit {
                explicit_binders.push(binder_type);
            }
        }
        let result = cursor.body().expect("a cursor past every entry");
        let Some(reduced) = reduce_with(context, &result).probed()? else {
            return Ok(None);
        };
        whnf = reduced;
    }
    if !remaining.is_empty() {
        return Ok(None);
    }
    if let Some(mut shape) = monad_shape(context, &whnf)? {
        // A context slot that is one of the telescope's own binders — the `M` of `Try(M, E, A)` under `(@M: (Type) -> Type, …, m: Try(M, E, A), …)` — keys on nothing by itself, and is the base an argument fixes: `Try/rescue(t, h)!` lifts as the action `t` was declared over, exactly as a binder-headed result below does. A slot no argument settles stays `None`, compatible with any region.
        let params: Vec<Term> = match &*whnf {
            Subterm::StructType(struct_type) => struct_type.params.clone(),
            Subterm::InductType(induct_type) => induct_type.params.clone(),
            _ => Vec::new(),
        };
        let context_params = params.split_last().map_or(&[][..], |(_, context)| context);
        for (slot, param) in shape.context.iter_mut().zip(context_params) {
            if slot.is_none()
                && let Subterm::Var(var) = &**param
                && let Some(base) = var.as_free()
            {
                *slot = binder_key(context, base, &explicit_binders, args)?;
            }
        }
        return Ok(Some(shape));
    }

    // A result headed by one of the telescope's own binders — `M(Result(E, A))` under `(@M: (Type) -> Type, …, m: Try(M, E, A))` — is the base an argument fixes: the explicit parameter whose declared type mentions the binder is read against its argument's own declared shape, position for position, so `Try/run(t)!` lifts as the action `t` was declared over. Still a read: nothing elaborates, and an argument that keys on nothing at that position abstains.
    let Subterm::Apply(apply) = &*whnf else {
        return Ok(None);
    };
    let Subterm::Var(var) = &*apply.head else {
        return Ok(None);
    };
    let Some(&base) = var.as_free() else {
        return Ok(None);
    };
    let Some(head) = binder_key(context, &base, &explicit_binders, args)? else {
        return Ok(None);
    };
    let arguments: Vec<Term> = apply.params().cloned().collect();
    let context_args = arguments
        .split_last()
        .map_or(&[][..], |(_, context)| context);
    let keys = context_keys(context, context_args)?;

    Ok(Some(MonadShape {
        head,
        context: keys,
    }))
}

/// What `arg`, read before it is elaborated, is read in as where it is settled — a literal, or a closed call written whole: no index loose, no local, no metavariable, no level one and no elaboration-only node but a written name. It is read in as what elaboration makes of it, where that holds no metavariable or level one either. Elaborated as an oracle elaborates a candidate and undone after: nothing parks inside an oracle, so elaborating such a term writes solutions and level constraints alone, which the rollback takes back.
fn settled(context: &mut Context, arg: &Lowered) -> Result<Option<Term>, Error> {
    if !arg.closed()
        || arg.has_local_free()
        || arg.has_metavar()
        || arg.has_universe_meta()
        || writes_beyond_names(arg)
    {
        return Ok(None);
    }
    let mark = context.solution_mark();
    let elaborated = context
        .with_oracle(|context| elaborate(context, arg, Mode::Infer))
        .probed();
    context.rollback_solutions(mark);
    context.end_solutions(mark);

    Ok(elaborated?
        .map(|(term, _)| term)
        .filter(|term| !term.has_metavar() && !term.has_universe_meta()))
}

/// Whether `term` holds an elaboration-only node other than a written name.
fn writes_beyond_names(term: &Lowered) -> bool {
    match &**term {
        Node::Transient(Transient::Name(_) | Transient::Method(_)) => false,
        Node::Transient(_) => true,
        Node::Core(_) => {
            term.has_transient() && recurse(|| term.any_child_term(&mut writes_beyond_names))
        }
    }
}

/// The key `base`, a binder of the declared telescope, is fixed at by the explicit arguments: the first explicit parameter whose declared type applies `base` takes its argument's head, and one whose declared type is a nominal application with `base` in a context slot takes the key its argument's shape has there. `None` where no argument settles it.
fn binder_key(
    context: &mut Context,
    base: &Free,
    explicit_binders: &[Term],
    args: &[Lowered],
) -> Result<Option<HeadKey>, Error> {
    let is_base = |term: &Term| matches!(&**term, Subterm::Var(var) if var.as_free() == Some(base));

    for (parameter_type, arg) in explicit_binders.iter().zip(args) {
        let Some(parameter) = reduce_with(context, parameter_type).probed()? else {
            return Ok(None);
        };
        let positions: Vec<Term> = match &*parameter {
            Subterm::Apply(apply) if is_base(&apply.head) => {
                return Ok(action_result_shape(context, arg)?.map(|shape| shape.head));
            }
            Subterm::StructType(struct_type) => struct_type.params.clone(),
            Subterm::InductType(induct_type) => induct_type.params.clone(),
            _ => continue,
        };
        let Some(parameter_head) = HeadKey::of_whnf(&parameter) else {
            continue;
        };
        let Some(shape) = action_result_shape(context, arg)? else {
            continue;
        };
        if shape.head != parameter_head {
            continue;
        }
        let context_positions = positions
            .split_last()
            .map_or(&[][..], |(_, context)| context);
        for (index, position) in context_positions.iter().enumerate() {
            if is_base(position)
                && let Some(Some(key)) = shape.context.get(index)
            {
                return Ok(Some(key.clone()));
            }
        }
    }

    Ok(None)
}

/// Elaborate an infix operator ([`LoweredInfix`]) as a concept method call. Both operands are checked at a fresh operand-type metavar `?T`, which the operator awaits as a call awaits its implicits: an expected result type pins it for an operator whose method returns its operand type, an operand that is no literal pins it from its own type, and a literal read while it is open waits for it. So `1 + flt` resolves to `Flt` whichever side the literal is on, and literals nothing pins take their default together where the operator completes.
///
/// Dispatch is then **one path**: every operator desugars to a projection of a witness of its `/std/ops` concept ([`SyntaxRegistry::operator_method`](curios_common::SyntaxRegistry::operator_method)) — `a + b` ≙ `Add/add(a, b)`, intrinsics included, resolved by the same engine that fills `use` slots (so `no witness of Add(Point)` is the single error vocabulary, and what an operator means at a type is entirely a question of which witnesses exist). There are no carved-out operators: `&&`/`||` project `And`/`Or`, and `!=` projects `Eql`'s `eql` and negates it, written as the intrinsic `xor(·, true)` that `Bool/not` unfolds to, so the term names no declaration a scheduler would have to order the operator's item after, and conversion reads it as the comparison's negation. Every result type is read from the declaration. The node never survives elaboration; witness projections over the statically-known intrinsic witnesses collapse back to bare `Intrinsic` code in the backend (`And(Bool)`/`Or(Bool)` collapse to `BoolAnd`/`BoolOr` exactly as `Eql(Bool)` collapses to `BoolEql` — see the codegen parity tests).
pub fn elaborate_infix(
    context: &mut Context,
    infix: &LoweredInfix,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    // `?T`: the operand type shared by both sides.
    let sort = context.universes_mut().fresh_sort();
    let operand_type = context.fresh_hole_metavar(sort, term.extent());

    let OperatorMethod {
        method: target,
        form,
    } = context.syntax().operator_method(infix.op);
    let field_name = target.field;
    let concept_name = Global::Authored(target.concept.qualifier());
    let method = infix_method(
        context,
        infix.op,
        &concept_name,
        field_name,
        &operand_type,
        term,
    )?;

    // An operator whose method returns the concept parameter is pinned by an expected result type straight away; one that returns a fixed type says nothing about its operands, so only the operands can pin it. The concept declaration is the single source of that distinction.
    if method
        .as_ref()
        .is_some_and(|method| method.returns_operand(&operand_type))
        && let Mode::Check(expected) = &mode
    {
        expect_as(context, term, &operand_type, expected)?;
    }

    // The operands as written, each at `?T`. A literal read while `?T` is open waits for it, the operator being the term that awaits it: the other operand pins it, or the operator's completion gives the literals their default.
    let operand = |position| {
        Mode::Check(Expectation::of(
            operand_type.clone(),
            ArgumentSite {
                callee: CalleeId::Operator(infix.op),
                parameter: None,
                plicity: Plicity::Explicit,
                position,
            },
        ))
    };
    let left = elaborate(context, &infix.left, operand(0))?.0;
    let right = elaborate(context, &infix.right, operand(1))?.0;

    // The registry entry was absent — report it now that the operand type has structure to name.
    let Some(method) = method else {
        let head = Term::unwrap_or_clone(reduce_with(context, &operand_type)?);
        return Err(Error::operator_undefined(
            infix.op.symbol().to_string(),
            head,
        ));
    };

    // The witness goal is resolved where it stands, as an omitted `use` argument nothing after it names is: it resolves, parks on a flex operand type, or defers to a later witness registration, and a definite miss reports `no witness of Add(Point)` — the single operator error vocabulary. Both operands are read by now, and no part of an operator names a dictionary, so resolution is the one source the slot has and nothing is left for it to wait on.
    resolve_witness_goal(
        context,
        method.slot,
        &method.goal,
        method.provenance.clone(),
        term,
    )?;

    // A swapped form reads the operands the other way round, each elaborated where it was written.
    let (first, second) = match form {
        MethodForm::Swapped => (&right, &left),
        MethodForm::Direct | MethodForm::Negated => (&left, &right),
    };
    let (arguments, result_type) = method.arguments(context, infix.op, first, second, term)?;
    let read = Subterm::Proj(Proj {
        head: method.witness.clone(),
        field: method.field.clone(),
    });
    let applied = Term::apply_marked(Term::from(read), arguments);
    let rebuilt = match form {
        MethodForm::Direct | MethodForm::Swapped => applied,
        MethodForm::Negated => Term::intrinsic(Intrinsic::BoolXor(
            applied,
            Term::intrinsic(Intrinsic::Bool(true)),
        )),
    };

    if let Mode::Check(expected) = &mode {
        expect_as(context, term, &result_type, expected)?;
    }

    Ok((rebuilt, result_type))
}

/// Check a lambda against an expected function type, matching the lambda's own binders to the expected telescope's slots by the alignment rule ([`align()`]) and inserting every hidden — implicit or witness — slot no binder was written for: the lambda-side counterpart of hidden-argument insertion at a call.
///
/// The marks decide the whole match before a domain is read: the plain binders are the explicit slots, in order, and between two of them the hidden binders written are the first of their run. The walk then visits the expected slots in order. A slot a binder was written for consumes it — the written domain (a hole when the annotation was omitted, or the annotation itself) is unified against the expected domain via `expect` — and a hidden slot with none is bound to a fresh variable at the expected domain.
///
/// A refusal is the misalignment's: an explicit slot with no binder is a missing-parameter arity error counting the explicit slots, a binder with no slot left is surplus, a hidden binder at a hidden slot of the other mark is out of order, and a marked binder standing at an explicit slot claims what no mark may.
///
/// The rebuilt lambda carries the *complete canonical* telescope — inserted binders included, each under its slot's mark — so it re-checks against the same type consuming every binder directly and inserting nothing (idempotence, required for caching, parked-work replay, zonk, and archive restoration). Each rebuilt domain is the *expected* domain rather than the written hole, so re-closing it captures any free names it mentions — keeping nested lambda domains de-Bruijn-correct for `zonk`/`erase`.
pub fn elaborate_func_check(
    context: &mut Context,
    telescope: &Telescope<Lowered, Lowered>,
    written_plicities: &[Plicity],
    term: &Lowered,
    expectation: Expectation,
) -> Result<(Term, Term), Error> {
    let reduced_expected = reduce_with(context, &expectation.type_)?;
    let ft = match Term::unwrap_or_clone(reduced_expected) {
        Subterm::FuncType(ft) => ft,
        Subterm::Metavar(_) if context.may_park() => {
            return park_checking(context, term, &expectation);
        }
        _ => {
            return Err(Error::not_a_function_type(expectation.type_.clone())
                .checked_as(expectation.site.as_ref()));
        }
    };
    let expected = expectation.type_;

    // How many of these slots a lambda must write. The hidden ones are inserted from the expected type, so they are the parameters an arity refusal may not count.
    fn explicit(plicities: &[Plicity]) -> usize {
        plicities
            .iter()
            .filter(|plicity| **plicity == Plicity::Explicit)
            .count()
    }

    // Where the binder at `member` was written, when the lowering located it: its annotation's place, read off the unopened telescope.
    fn written_at(telescope: &Telescope<Lowered, Lowered>, member: usize) -> Option<Extent> {
        let mut link = telescope;
        for _ in 0..member {
            match link {
                Telescope::Cons(_, _, rest, ..) => link = rest.body(),
                Telescope::Done(_) => return None,
            }
        }
        match link {
            Telescope::Cons(_, domain, ..) => domain.extent(),
            Telescope::Done(_) => None,
        }
    }

    let slots = ft.plicities();
    let fills = align(&slots, written_plicities).map_err(|misaligned| match misaligned {
        // Explicit slots against explicit binders, not the totals: the hidden slots are inserted rather than written, so a total names a count the author may not write — and did, pointing at the very spelling the surplus arm below refuses.
        Misaligned::Missing => {
            Error::wrong_number_of_arguments(explicit(&slots), explicit(written_plicities))
        }
        // Written binders remain but every slot is claimed, and these claim nothing. No count pair says that — `(x, @A) => …` against `(x: Nat) -> Nat` agrees on totals *and* on explicit counts — so the surplus itself is the diagnosis.
        Misaligned::Extra { member } => {
            Error::surplus_func_binders(written_plicities.len() - member, slots.len())
        }
        // A hidden binder written where a hidden slot of the other mark stands: it skipped a slot it may leave out only together with everything after it.
        Misaligned::Mark { member, slot } => Error::hidden_member_out_of_order(
            written_plicities[member],
            slots[slot],
            ft.telescope.hints()[slot],
        )
        .at_opt(written_at(telescope, member)),
        // A marked binder with no hidden slot left in its run. It stands at the explicit slot the plain binders before it have reached, which a mark can never claim, or past the last slot, where it claims nothing.
        Misaligned::Surplus { member } => match stands_at(&slots, written_plicities, member) {
            Some(slot) => Error::BinderPlicityMismatch {
                site: BinderSite::Parameter,
                position: slot + 1,
                binder: ft.telescope.hints()[slot].map(str::to_string),
                expected: slots[slot],
                written: written_plicities[member],
            },
            None => Error::surplus_func_binders(written_plicities.len() - member, slots.len()),
        },
    })?;

    let mut domains: Vec<(Plicity, Free, Term)> = Vec::new();
    let body = context.with_frame(|context| {
        let mut written = telescope.cursor();
        let mut expecting = ft.telescope.cursor();

        for (slot, fill) in slots.iter().zip(&fills) {
            let Entry {
                domain: e_domain, ..
            } = expecting.entry().expect("a mark stands at an entry");
            let name = match fill {
                // A binder was written for this slot. Unify the *rebuilt* written annotation against the expected domain (`expect` reduces both sides; an omitted annotation is a hole `check` births and `expect` solves to the expected domain).
                Fill::Written(_) => {
                    let Entry {
                        domain: w_domain, ..
                    } = written
                        .entry()
                        .expect("the alignment matched a written binder to this slot");
                    let w_domain = check_is_sort(context, &w_domain)?.0;
                    expect(context, term, &w_domain, &e_domain)?;
                    let place = written_place(written.label());
                    let name = written.advance_labelled(|label| context.fresh_from(label));
                    context.open_site(place, &w_domain, Binding::Slot);
                    name
                }
                // A hidden slot no binder was written for: a real fresh bound variable, checked at the expected domain.
                Fill::Implicit | Fill::Witness => context.fresh(None),
            };
            // Under the *expected* slot's mark, so a `use` slot joins the witness scope and resolution in later domains and the body finds it there.
            context.enter(&name, &e_domain, *slot);
            expecting.advance(Term::free_var(&name));
            domains.push((*slot, name, e_domain));
        }

        let body = written.body().expect("a cursor past every entry");
        let output = expecting.body().expect("a cursor past every entry");
        context.open_body();
        check(context, &body, output)
    })?;

    // Materialized before the binders close over it, as a block's bindings are: the capture then walks the body in its own size, not each committed occurrence's spine.
    let body = zonk_solved_term_metas(context, &body);

    Ok((Term::func_marked(domains, body), expected))
}

/// Synthesize a function type from a lambda's own domain annotations — the mirror of `elaborate_func_type`. Without an expected type no binders can be inserted, so the lambda's written plicity sequence is already canonical: the walk keeps each written mark, entering a `use` binder into the witness scope for later domains and the body, and the synthesized `FuncType`/rebuilt `Func` both carry exactly that sequence. A domain that stays an unconstrained hole (the bare `(x) => …` sugar, or `(x : _)`) offers nothing to synthesize from, so inference fails — unless `settle` carries the lambda term: the term that awaits its type has read its parts, so no structure is coming from the expectation, so the hole is replaced by a metavariable named after its binder ([`MetavarOrigin::Domain`](curios_core::MetavarOrigin)), pinned by the body or by whatever the settled type later unifies with, and reported by zonk as the parameter whose type was never determined when nothing ever pins it. The rebuilt lambda and its type share the same closed domains, so both stay de-Bruijn-correct.
pub fn elaborate_func_infer(
    context: &mut Context,
    telescope: &Telescope<Lowered, Lowered>,
    plicities: &[Plicity],
    settle: Option<&Lowered>,
) -> Result<(Term, Term), Error> {
    // The settle scope is captured before the walk assumes a single binder: every domain metavariable is born at the settling expectation's own frame, never under the lambda's, which is what the embedded-metavariable exemption in `solve` needs to commit the settled type.
    let scope = settle.map(|_| context.domain_scope());

    // One walk, each domain opened once at the binders before it, rather than a recursion reopening the rest per binder.
    fn walk(
        context: &mut Context,
        telescope: &Telescope<Lowered, Lowered>,
        plicities: &[Plicity],
        settle: Option<(&Lowered, &DomainScope)>,
        domains: &mut Vec<(Plicity, Free, Term)>,
    ) -> Result<(Term, Term), Error> {
        let mut cursor = telescope.cursor();

        while let Some(Entry { hint, domain, .. }) = cursor.entry() {
            let domain = check_is_sort(context, &domain)?.0;

            // A domain nothing pins is refused here rather than left to fail obscurely downstream — but only a silent hole is: a written `?` domain is the author asking what the domain is, and it rides on to zonk's report (`MetavarOrigin` states the rule). A lambda being settled instead admits the hole as a named domain metavariable, per the function's contract above.
            let reduced = reduce_with(context, &domain)?;
            let domain = match &*reduced {
                // A `use` member states no type of its own, so one no annotation states has none here: a lambda being settled cannot admit it either, a domain left to unification being no concept application, which is all resolution answers.
                Subterm::Metavar(metavar)
                    if metavar.is_hole() && plicities[domains.len()] == Plicity::Witness =>
                {
                    return Err(Error::witness_member_never_stated());
                }
                Subterm::Metavar(metavar) if metavar.is_hole() => match settle {
                    None => {
                        return Err(Error::domain_never_determined(hint.map(str::to_string)));
                    }
                    Some((lambda, scope)) => {
                        let result = context
                            .metavar_entry(metavar.id)
                            .map(|entry| entry.result().clone())
                            .unwrap_or_else(Term::type_ground);
                        let binder = hint.map(str::to_string);
                        let named =
                            context.fresh_domain_metavar(scope, result, lambda.extent(), binder);
                        context.solve_metavar(metavar.id, named.clone());
                        named
                    }
                },
                _ => domain,
            };

            let plicity = plicities[domains.len()];
            let place = written_place(cursor.label());
            let name = cursor.advance_labelled(|label| context.fresh_from(label));
            context.open_site(place, &domain, Binding::Slot);
            if plicity == Plicity::Witness {
                check_witness_domain(context, &domain)?;
            }
            context.enter(&name, &domain, plicity);
            domains.push((plicity, name, domain));
        }

        let body = cursor.body().expect("a cursor past every entry");
        match settle {
            // A settled lambda's body is read at a codomain left open: born here, under the binders, so that it may name them, and awaited by the term settling the lambda, so that a choice the body owns waits for that term as one in an argument does. What the body says of its type solves it.
            Some((lambda, _)) => {
                let sort = context.universes_mut().fresh_sort();
                let codomain = context.fresh_hole_metavar(sort, lambda.extent());
                let body = check(context, &body, codomain.clone())?;

                Ok((body, codomain))
            }
            None => elaborate(context, &body, Mode::Infer),
        }
    }

    let mut domains = Vec::new();
    let settle = match (settle, &scope) {
        (Some(lambda), Some(scope)) => Some((lambda, scope)),
        _ => None,
    };
    let (body, output) = context.with_frame(|context| {
        context.open_body();
        walk(context, telescope, plicities, settle, &mut domains)
    })?;

    Ok((
        Term::func_marked(domains.clone(), body),
        Term::func_type_marked(domains, output),
    ))
}
