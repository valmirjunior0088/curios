use {
    super::{
        Fill, Misaligned, align, called_at, check_witness_domain, connective, flexible,
        held_to_fields, insert_implicit_argument, insert_witness_argument, stands_at,
    },
    crate::{
        BinderSite, Binding, Context, DomainScope, EmbeddingSite, Error, Expectation, Mode,
        MonadHead, Occurrence, ParkedWork, Provenance, Resolution, Restriction, SlotPositions,
        TupleLiteral, Waiting, annotated, blocked_on_metavar, callee, check, check_as,
        check_is_sort, convert, differ, elaborate, equate, expect_as, has_witness_at, is_prop,
        metavar_origins, metavar_spines, mismatch_at, monad_of, no_witness_error, pending,
        read_by_value, reduce_with, reference, resolve_witness, resolve_witness_goal,
        resolve_witness_goal_or, resolved_for_display, resolves, states_a_type, stuck_on_metavar,
        written_place, zonk_solved_term_metas,
    },
    curios_common::{InfixOp, Plicity, Symbol},
    curios_core::{
        Advance, ArgumentSite, Bound, Build, CalleeId, Entry, Extent, Field, Free, Func, Global,
        HeadKey, Intrinsic, Let, MetavarId, Names, Nat, Probe, Proj, Quality, StructType, Subterm,
        Telescope, Term, TupleType, WitnessKey, WitnessOrigin, WitnessRole, method_labels,
    },
    curios_num::{Floating, Integer, Natural},
    curios_surface::{
        Bang, Lowered, LoweredInfix, LoweredNumLit, MethodForm, Node, Numeral, OperatorMethod,
        embed,
    },
    curios_tracing::profile,
    std::{
        collections::{BTreeMap, BTreeSet},
        slice,
    },
};

/// The type and the value of one binding of a block, whose annotation is `type_` and whose value is `body`.
fn elaborate_bound(
    context: &mut Context,
    type_: &Lowered,
    body: &Lowered,
) -> Result<(Term, Term), Error> {
    // A silent hole as the annotation is the lowering of a typeless local `let x = e`: infer the body's type instead of checking the body against the hole. This is what lets a lambda/tuple/atom body — which `check` against an unsolved hole would reject — be bound without an annotation. A written goal `let x : ? = e` is a bare metavariable too but not a hole (`MetavarOrigin` states the rule): it takes the annotation path below, as every other annotation site does, so the goal term is elaborated, solved by the check and reported by zonk. Otherwise check the body against the (possibly partial) annotation.
    match &**type_ {
        Node::Core(Subterm::Metavar(metavar)) if metavar.is_hole() => {
            let (body_elaborated, inferred) = elaborate(context, body, Mode::Infer)?;
            Ok((inferred, body_elaborated))
        }
        // The body is checked against — and the binder assumed at — the *rebuilt* annotation: insertion saturates applications during elaboration, and a lowered (under-applied) type reaching the reducer would open a telescope at the wrong arity.
        _ => {
            let type_elaborated = check_is_sort(context, type_)?.0;
            let stated = Expectation::stated(type_elaborated.clone());
            let body_elaborated = check_as(context, body, stated)?;
            Ok((type_elaborated, body_elaborated))
        }
    }
}

/// Elaborate a local `let` block. The bindings are a flat `Vec` in one node, so this loops over them — elaborating each binding's type/body, minting its binder, and defining it in a single frame — rather than recursing once per binding, which a long straight-line sequence of `let`s would overflow the stack with. The tail continues with one ordinary (recursive) `elaborate`, its depth bounded by how the tail nests, not by chain length. Rebuilding is one `Term::let_block`, which closes the bindings back into a single flat `Let` in one pass. The whole block is one source term with one extent, stamped by `elaborate`'s wrapper — no per-binding extent bookkeeping.
pub fn elaborate_let(
    context: &mut Context,
    let_: &Let<Lowered>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    profile!("binding::elaborate_let");
    // The type a `!` in this block reads its region off, where the block is checked: what a binding of the region's monad is an action of.
    let region = match &mode {
        Mode::Check(expected) => Some(expected.type_.clone()),
        Mode::Infer => None,
    };
    context.with_frame(|context| {
        let mut label_terms = Vec::<Lowered>::with_capacity(let_.bindings().len());
        let mut triples = Vec::<(Free, Term, Term)>::with_capacity(let_.bindings().len());

        for (index, binding) in let_.bindings().iter().enumerate() {
            let (type_, body) = {
                let refs = label_terms.iter().collect::<Vec<_>>();
                (
                    binding.type_().instantiate(&refs),
                    binding.value().instantiate(&refs),
                )
            };

            let births = context.mark_births();
            let bound = elaborate_bound(context, &type_, &body);
            context.note_informed(births, body.place());
            context.end_births(births);
            let (type_elaborated, body_elaborated) = bound?;
            let written = let_.tail().label(index);
            let label = context.fresh_from(written);
            let place = written_place(written);
            let binding = context.site_binding(place, region.as_ref());
            context.open_site(place, &type_elaborated, binding);

            // Define the binding with the *rebuilt* body so the tail's type-level evaluation does not reduce through the lowered (under-applied) original, its committed solutions substituted: a solved metavariable left in it stands over a spine of every binding before it, which each reduction through the definition would read again, a chain of definitions paying its length at every link. The type stays as written, since what a tail's unification solves from it is spelled as it is.
            let body_elaborated = zonk_solved_term_metas(context, &body_elaborated);
            context.define_assuming(&label, &type_elaborated, &body_elaborated);

            label_terms.push(Lowered::free_var(&label));
            triples.push((label, type_elaborated, body_elaborated));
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
        // What the block recorded names a binding by its label, which says nothing of what it stands for: a type told to its reader reads one nobody named as its value, taken while the block stands ([`Context::unnamed_labels`]).
        for (label, ..) in &triples {
            let by_value = context.by_value(&Term::free_var(label));
            context.record_label(*label, by_value);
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

/// The type a block answers where it ends, from `type_`, its tail's. The block's frame leaves with what each label stands for, so the type names none of them: `values` pairs each label with what it stands for, in binding order. It is how the certifier types a `let`, which reads a term by value (`curios-cert`'s `Scope::by_value`).
///
/// A label the type itself names is read as its value, and so is one in the solution of a metavariable the type holds, which is read as that solution first. One in the spine of an unsolved metavariable is the argument a later solution is read through, which a problem parked in the block may still give: the metavariable is restricted to the binders that remain ([`Context::block_restriction`]). Whatever still names a label, a hole something else fills among it, is read by value where it stands, its spine with it.
pub fn leaving(context: &mut Context, type_: Term, values: &[(Free, Term)]) -> Term {
    if !type_.mentions_any(&Names::new(values.iter().map(|(label, _)| *label))) {
        return type_;
    }

    let mut type_ = zonk_solved_term_metas(context, &type_);
    while let Some((id, provenance, restriction)) = restriction_leaving(context, &type_, values) {
        context.restrict_metavar(id, provenance, restriction, None);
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
            // A function read as no part of a term, an outer one's body or a block's tail or an arm, asks here what a part is asked by what reads it ([`check_part`]), where a term awaits its type: what that term has yet to read may say what the function takes.
            if !expected.now {
                let spelled = zonk_solved_term_metas(context, &expected.type_);
                if context.awaits_any(&spelled)
                    && blocked_on_metavar(context, term, &spelled, &BTreeSet::new())?
                {
                    return park_checking(context, term, &expected.at(spelled));
                }
            }
            elaborate_func_check(context, telescope, &plicities, term, expected)
        }
        // No expectation reaches this one, so a parameter with no annotation is its body's to type, as it is for a function a call settles, or a later line's. A call's own head is among them, read ahead of its arguments: what the body settles is settled before they are, and one that asks otherwise is refused against it.
        Mode::Infer if !annotated(context, func) => context
            .awaiting(|context| elaborate_func_infer(context, telescope, &plicities, Some(term))),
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

/// Check `part`, written among the parts a term is read in, a call's arguments, a literal's fields, a list's elements or an operation's operands, at `expectation`. A function one of whose domains is still open waits, since a part read after it may say what it takes ([`blocked_on_metavar`]); any other form that waits sets itself aside. `pinned` is what a call's result type will give of the rest of it, which a function whose codomain it leaves open waits for, and is empty anywhere else.
///
/// **Asked here, for every term that reads parts beside one another**, so what a function takes is said by any of them, whichever kind of term holds the two.
pub fn check_part(
    context: &mut Context,
    part: &Lowered,
    expectation: Expectation,
    pinned: &BTreeSet<MetavarId>,
) -> Result<Term, Error> {
    let waits = matches!(&**part, Node::Core(Subterm::Func(_)))
        && blocked_on_metavar(context, part, &expectation.type_, pinned)?;
    match waits {
        true => park_checking(context, part, &expectation).map(|(stand_in, _)| stand_in),
        false => check_as(context, part, expectation.read_now(part)),
    }
}

/// Resolve a polymorphic numeric literal ([`LoweredNumLit`]) to a concrete scalar intrinsic. In `Check` mode the expected type pins the choice. One still stuck on an unsolved metavariable that a term awaits parks the literal: what that term has yet to read may give the type, and where nothing does, the term's completion gives the numerals it awaits their shape default together ([`Context::complete`], [`numeral_default`]). Where no term awaits the type, and in `Infer` mode, the literal takes its shape default at once, so the next line reads a type. Decimal literals never reach here; they parse straight to `Flt`.
pub fn elaborate_num_lit(
    context: &mut Context,
    num_lit: &LoweredNumLit,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let expected = match &mode {
        Mode::Check(expected) => expected,
        // Inferred, a numeral is the value its variant states at the carrier the variant names, which is its default: nothing is realized, so nothing can be refused.
        Mode::Infer => {
            return match num_lit {
                LoweredNumLit::Number(numeral) => {
                    let default = numeral_default(context, [num_lit])?;
                    Ok((Term::intrinsic(defaulted(numeral)), default))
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
            if context.awaits_any(&spelled) {
                return park_checking(context, term, &expected.at(spelled));
            }
            // No term awaits the type, so nothing more is coming: the shape default, at once. The closing `expect` solves a bare metavariable to it, and parks the comparison with a type stuck on one.
            Term::unwrap_or_clone(numeral_default(context, [num_lit])?)
        }
        false => Term::unwrap_or_clone(reduced),
    };

    let intrinsic = match (realize(num_lit, &target)?, num_lit) {
        (Some(intrinsic), _) => intrinsic,
        // A concrete expected type that is none of the literal's own. An unsigned numeral is a call of `/std/ops/Number`'s method there, where the type has a witness of it ([`numbered`]). Any other — a type with none, or `Nat` for a negative literal — has no realization: report against the literal's own shape, through the rendering every mismatch gets, and hand it the number the literal is, so a function whose claim that number meets is named. Built from the raw expected term, the report would name the placeholder an operator's operand type arrives through rather than its solution: `"a" + 1` would refuse `1` against `?`.
        (None, LoweredNumLit::Number(numeral)) => {
            if let Numeral::Natural(natural) = numeral
                && let Some(call) = numbered(context, natural, &Term::from(target), term)?
            {
                return elaborate(context, &call, mode);
            }
            let inferred = numeral_default(context, [num_lit])?;
            let given = Term::intrinsic(defaulted(numeral));
            return Err(mismatch_at(
                context,
                term,
                Some(&given),
                &inferred,
                expected,
                None,
            ));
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

/// The call an unsigned numeral is at `carrier`, a type that is none of the literal's own, where a witness of `/std/ops/Number` resolves at it: the concept's method on the natural the numeral spells, the carrier written, so the witness's slot is resolved where it is born. This is the one door to a numeral at a type parameter: the parameter's `Number` premise is the witness. `None` where no witness resolves, and where the concept is not declared, as in a unit elaborated beneath the library: the numeral is then refused against the type.
fn numbered(
    context: &mut Context,
    natural: &Natural,
    carrier: &Term,
    term: &Lowered,
) -> Result<Option<Lowered>, Error> {
    let number = context.syntax().number.number;
    let concept = Global::Authored(number.concept.qualifier());
    if context.concept(&concept).is_none() {
        context.withheld_name(concept)?;
        return Ok(None);
    }
    let Some(declaration) = context.struct_decl(&concept).cloned() else {
        return Ok(None);
    };
    let occurrence = Occurrence {
        instantiated: concept,
        extent: term.extent(),
    };
    let (_, universes) =
        context.instantiate_universe_bound(&declaration.universe_context, &(), occurrence)?;
    let goal = Term::struct_type_at(concept, universes, vec![carrier.clone()]);
    if !resolves(context, &goal, term)? {
        return Ok(None);
    }
    let spelled = Term::intrinsic(Intrinsic::Nat(Nat::new(natural.clone())));
    let call = Lowered::apply_marked(
        Lowered::registered_method(number),
        [
            (Plicity::Implicit, embed(carrier)),
            (Plicity::Explicit, embed(&spelled)),
        ],
    );

    Ok(Some(match term.extent() {
        Some(extent) => Lowered::placed(extent, call),
        None => call,
    }))
}

/// Whether the literal `term`, one that waits for its type ([`Waiting`]), may stand at `type_`, weak-head normal and stuck on nothing: what a type proposed for it is asked ahead of the literal's own check there. A numeral or a character may where it realizes ([`realize`]), a value past the type's range among them, which that check refuses for the value; a character at `/std/Char` too; an unsigned numeral where a witness of `/std/ops/Number` resolves (`numbered`); and a tuple at a tuple type of its fields' count and labels ([`held_to_fields`]), the fields themselves unread, since to read them is to elaborate them. Any other term says nothing here of its type.
pub fn literal_may_be(context: &mut Context, term: &Lowered, type_: &Term) -> Result<bool, Error> {
    let num_lit = match Waiting::of(term) {
        Some(Waiting::Numeral(num_lit)) => num_lit,
        Some(Waiting::Shape(TupleLiteral { fields, names })) => {
            return Ok(matches!(
                &**type_,
                Subterm::TupleType(TupleType { telescope })
                    if held_to_fields(fields.len(), names, telescope).is_ok()
            ));
        }
        _ => return Ok(true),
    };
    if !matches!(realize(num_lit, type_), Ok(None)) {
        return Ok(true);
    }

    match num_lit {
        LoweredNumLit::Number(Numeral::Natural(natural)) => {
            Ok(numbered(context, natural, type_, term)?.is_some())
        }
        LoweredNumLit::Number(Numeral::Integer(_)) => Ok(false),
        LoweredNumLit::Character(_) => {
            let character = Global::Authored(context.syntax().character.character.qualifier());

            Ok(matches!(
                &**type_,
                Subterm::StructType(StructType { name, .. }) if *name == character
            ))
        }
    }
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
                // Rounded by the model, as the decimal literal in `curios-surface` is, so what a numeral means as a binary64 is stated once in this repository. A magnitude past the largest finite value rounds to infinity, a value no literal can spell — refused like the `Byte` range above, never minted.
                let magnitude = numeral.magnitude();
                let value = Floating::of_natural(&magnitude);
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

/// The shape default numerals that wait on one type take together, a type each of them realizes at: `Int` where one is signed, since a signed numeral alone is an `Int`; `Nat` where one is an unsigned number; and the certified `/std/Char` only where every one is a character, a character realizing at `Nat` and `Int` as its code point. A numeral alone is the case of one. Refused only where `Char` is to be named and is not in hand ([`Context::named_structure`]).
pub fn numeral_default<'a>(
    context: &Context,
    literals: impl IntoIterator<Item = &'a LoweredNumLit>,
) -> Result<Term, Error> {
    let (mut signed, mut number) = (false, false);
    for literal in literals {
        match literal {
            LoweredNumLit::Number(numeral) if numeral.is_signed() => signed = true,
            LoweredNumLit::Number(_) => number = true,
            LoweredNumLit::Character(_) => {}
        }
    }

    match (signed, number) {
        (true, _) => Ok(Term::intrinsic(Intrinsic::IntType)),
        (false, true) => Ok(Term::intrinsic(Intrinsic::NatType)),
        (false, false) => context.named_structure(context.syntax().character.character),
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
    /// The method's type at `?T`, as a telescope: two plain slots, the operands', and any hidden one the declaration carries beside them, each under its mark — so an inserted argument is filled by the convention its slot declares — and the codomain that is the operator's result type.
    signature: Telescope<Term>,
}

impl InfixMethod {
    /// Whether the method returns the concept parameter itself (`add(A, A) -> A`) rather than a fixed type (`eql(A, A) -> Bool`).
    ///
    /// Read from the terminal payload without opening the telescope: `operand_type` is a metavariable term and therefore closed, so it carries no bound variable an opening would have to substitute for, and comparing it to the codomain *under* the binders is exact. A codomain that genuinely mentions an operand binder can never equal it, and is classified as not returning the operand — the conservative answer, since all it forgoes is an early pin.
    fn returns_operand(&self, operand_type: &Term) -> bool {
        self.signature.terminal() == operand_type
    }

    /// The operator's arguments and result type: the two written operands in its plain slots, and one inserted argument in every hidden slot the method declares.
    ///
    /// A concept method is not required to be exactly binary. `Div` states the domain its carrier's division is defined on and takes a proof of it, so `a / b` has a third slot to fill — filled here the way an omitted argument is filled at any other application, which is what routes it through the same discharge.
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
        let mut operands = [left, right].into_iter();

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
                    ArgumentSite {
                        callee: CalleeId::Operator(op),
                        parameter: None,
                        plicity,
                        position,
                    },
                    origin,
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
                Plicity::Explicit => operands
                    .next()
                    .expect("an operator's method takes two plain arguments")
                    .clone(),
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
/// `None` when the concept has no registry entry — an exotic embedding that elaborates without the embedded prelude, where the operator has nothing to dispatch through. The caller reports that once the operands are elaborated, so the diagnostic still names a reduced operand type. A concept in hand is refused by the method's name where it declares no such method, and as a call of the method is where the method is no function or takes other than two plain arguments: an operator writes its two operands and nothing more.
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
        context.withheld_name(*concept_name)?;
        return Ok(None);
    }
    let Some(struct_decl) = context.struct_decl(concept_name).cloned() else {
        return Ok(None);
    };

    // Projection is positional over the *instantiated* field telescope (`Structure::fields_at` peels the leading parameter binders, exactly as `elaborate_proj` resolves a label), so the method's position among the concept's fields is the index — no parameter offset.
    let Some(index) = method_labels(&struct_decl)
        .iter()
        .position(|field| *field == field_name)
    else {
        return Err(Error::concept_without_method(*concept_name, field_name).at_opt(term.extent()));
    };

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
    let method_func_type = called_at(context, &witness, &method_type)?;
    let plain = method_func_type
        .telescope
        .marks()
        .into_iter()
        .filter(|mark| *mark == Plicity::Explicit)
        .count();
    if plain != 2 {
        return Err(Error::wrong_number_of_arguments(plain, 2)
            .of_callee(callee(context, &CalleeId::Operator(op)))
            .at_opt(term.extent()));
    }
    Ok(Some(InfixMethod {
        slot,
        goal,
        witness,
        provenance,
        field,
        signature: method_func_type.telescope,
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

    // Strict postponement: a region whose monad is not yet rigid, headed by a metavariable or a field of a witness still to be found, parks the whole bang and re-checks when the expected type's metavariables solve; the drain reports the region as undetermined if they never do.
    let region = reduce_with(context, &expected.type_)?;
    if stuck_on_metavar(context, &region) {
        return park_checking(context, term, expected);
    }

    // Auto-lift, decided off the action elaborated by itself: a monad other than the region's means the action is wrapped in `/std/ops/Monad/Lift`'s `lift`, whose `use` slot resolves the declared embedding — or reports the missing edge. An action of no monad's type stands as written, for the bind to refuse; the explicit `Monad/lift(action)` spelling always remains.
    let action = match elaborated_action(
        context,
        &bang.action,
        &region,
        &expected.type_,
        term.extent(),
    )? {
        Some(action) => action,
        None => bang.action.clone(),
    };

    // The bind's monad is the region's, supplied before any action is checked. Left to the bind call's own inference, `M` is pinned by whichever side unifies first — the action's type, since arguments elaborate before the result meets the expected type — so an action of another monad no lift wraps would fix the region to *its* monad, and the mismatch would surface at the outermost `!` of the region, against an action that was never wrong.
    //
    // **Whether the region is a monad at all is decided here, not left to the wrapper.** The region is already reduced and not flex, so its head is a former, a variable or an atom; a variable-headed region — `M(Nat)` under a `use Monad(M)` premise — is exactly what the imitation solves. `None` therefore means the head applies to nothing and `?M(?B)` can never meet it; a monad read and no witness of it means nothing to sequence through. Left to the wrapper, either would be reported against a premise of a call the author never wrote. Deciding both here changes no acceptance, only what the reader is told.
    let refused =
        |context: &mut Context| no_monad(context, [&expected.type_, &region], &bang.action);
    let Some(monad) = region_monad(context, &region, term.extent())? else {
        return Err(refused(context).at_opt(term.extent()));
    };
    let witness = sequencing_witness(context, &monad, term, refused)?;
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

/// The refusal of a `!` that runs `action` in a region of type `written`, which came to `reduced` and is no monad's, with the result that would sequence it ([`region_sequencing`]), each shown in its display form.
fn no_monad(context: &mut Context, [written, reduced]: [&Term; 2], action: &Lowered) -> Error {
    let result = context.stated_result().cloned();
    let action = action.clone();

    pending(
        context,
        [written, reduced],
        move |reporting, [written, reduced]| {
            // Undecided where the action leaves something waiting, and its monad may be known all the same.
            let mut sequencing = None;
            let _undecided = reporting.asking(|context| {
                sequencing = result.and_then(|result| region_sequencing(context, &result, &action));

                Ok(())
            });

            Error::bang_region_not_a_monad(
                resolved_for_display(reporting, &written),
                resolved_for_display(reporting, &reduced),
                sequencing.map(|sequencing| resolved_for_display(reporting, &sequencing)),
            )
        },
    )
}

/// The result the author of the function around `action` would write to sequence it there: the action's own monad at the one they wrote, `Io(Nat)` for a `Nat`, their `result` ([`Context::stated_result`]). `None` where that is a proposition, which no action answers, or a sort, whose readers read a type there, and where the action is refused itself or is of no monad.
fn region_sequencing(context: &mut Context, result: &Term, action: &Lowered) -> Option<Term> {
    if matches!(&*reduce_with(context, result).ok()?, Subterm::Sort(_))
        || is_prop(context, result).ok()?
    {
        return None;
    }
    let (_, type_) = elaborate(context, action, Mode::Infer).ok()?;
    let type_ = reduce_with(context, &type_).ok()?;
    if !is_action(context, &type_).ok()? {
        return None;
    }
    let monad = monad_of(context, &type_, &Term::type_ground()).ok()??;
    let sequencing = reduce_with(context, &Term::apply(monad, [result.clone()])).ok()?;

    Some(zonk_solved_term_metas(context, &sequencing))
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

/// The `Monad` witness a `!` sequences through, resolved where the `!` stands, as an operator resolves the witness it dispatches through ([`infix_method`]): a region whose monad has none is refused as a region that is no monad, with what `refused` answers. `None` where the registry names no `Monad` concept — an embedding elaborating without the prelude — and the wrapper then asks for the witness itself.
fn sequencing_witness(
    context: &mut Context,
    monad: &Term,
    term: &Lowered,
    refused: impl FnOnce(&mut Context) -> Error,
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
    resolve_witness_goal_or(context, slot, &goal, provenance, term, |context, _| {
        refused(context)
    })?;

    Ok(Some(witness))
}

/// The region's monad as a term — `λx. T(c̄, x)` for a region `T(c̄, v)` — read by unifying `?M(?B)` with the region: the flex-apply imitation commits the function the region's `Monad` witness is declared at, exactly the solution the bind call's own instantiation reaches, and the equation it leaves solves `?B` to the region's value. The imitation is asked for ([`Context::imitating`]), which says that `?M` is a monad though no goal of it is minted yet, where a call's waits for its term to complete: the region is the `!`'s expectation, and no part read later says what its monad is. `None` where the imitation does not apply — a region whose head is no nominal or intrinsic former — and the bind call then infers the monad itself.
fn region_monad(
    context: &mut Context,
    region: &Term,
    extent: Option<Extent>,
) -> Result<Option<Term>, Error> {
    let sort = context.universes_mut().fresh_sort();
    let binder = context.fresh(None);
    let former = Term::func_type([(binder, sort.clone())], sort.clone());
    let (metavar, monad) = context.fresh_hole(former, extent);
    let value = context.fresh_hole_metavar(sort.clone(), extent);
    let applied = Term::apply(monad.clone(), [value]);
    // The imitation is a probe: a conversion that fails for any reason but the budget falls back to the abstraction.
    let imitated = context
        .imitating(metavar, |context| convert(context, &sort, &applied, region))
        .probed()
        .map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::convert_exhausted(applied.clone(), region.clone(), refusal)
            })
        })?;
    match imitated {
        Some(true) => Ok(Some(monad)),
        _ => monad_of(context, region, &sort),
    }
}

/// Whether `type_`, weak-head normal, is an action of a monad: a former a `Monad` witness stands at, declared, elaborated or not, or a premise's ([`has_witness_at`]) — the concept the registry's bind is a method of — or a variable applied, whose witness is a premise the resolution of an embedding asks for. Asked of every witness the unit declares, so where the witness is written does not decide whether an action is embedded, and [`Error::Poisoned`] where the one that would decide it may be a witness the parser could not read.
pub fn is_action(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    let Some(former) = HeadKey::of_whnf(type_) else {
        return applies_a_monad(context, type_);
    };
    let monad = Global::Authored(context.syntax().monad.bind.concept.qualifier());

    has_witness_at(context, &monad, &[MonadHead::Former(former)])
}

/// Whether a `!` runs an action of type `type_` in a region of type `region`, as far as the heads of the two say: the region is a monad's, and the action is of that monad or of one an edge embeds in it. It is what [`elaborate_bang`] settles by elaborating the action and resolving its witnesses, for a reader that may do neither ([`has_witness_at`]).
pub fn bang_runs(context: &mut Context, type_: &Term, region: &Term) -> Result<bool, Error> {
    let region = reduce_with(context, region)?;
    let Some(here) = MonadHead::of(context, &region)? else {
        return Ok(false);
    };
    let monad = Global::Authored(context.syntax().monad.bind.concept.qualifier());
    if !has_witness_at(context, &monad, slice::from_ref(&here))? {
        return Ok(false);
    }
    let type_ = reduce_with(context, type_)?;
    let Some(own) = MonadHead::of(context, &type_)? else {
        return Ok(false);
    };
    if own == here {
        return Ok(true);
    }
    let lift = Global::Authored(context.syntax().lift.lift.concept.qualifier());

    has_witness_at(context, &lift, &[own, here])
}

/// Whether `type_`, weak-head normal, is a variable of the enclosing scope applied as a monad is, by the variable's own type: one that takes a type last and answers a type, as `M: (Type) -> Type` does. A family over values is applied alike, and `P(n)` is no action, a proposition least of all.
fn applies_a_monad(context: &mut Context, type_: &Term) -> Result<bool, Error> {
    let Subterm::Apply(apply) = &**type_ else {
        return Ok(false);
    };
    let Subterm::Var(var) = &*apply.head else {
        return Ok(false);
    };
    let Some(assumed) = var
        .as_free()
        .and_then(|name| context.assumption(name))
        .cloned()
    else {
        return Ok(false);
    };
    let Some(assumed) = reduce_with(context, &assumed).probed()? else {
        return Ok(false);
    };
    let Subterm::FuncType(former) = &*assumed else {
        return Ok(false);
    };
    let mut cursor = former.telescope.cursor();
    let mut last = None;
    while let Some(Entry { domain, .. }) = cursor.entry() {
        cursor.advance_fresh(|hint| context.fresh(hint));
        last = Some(domain);
    }
    let answer = cursor.body().expect("a cursor past every entry");
    let Some(last) = last else {
        return Ok(false);
    };

    Ok(is_of_types(context, &last)? && is_of_types(context, &answer)?)
}

/// Whether `sort` comes to a sort of types, `Type` at any level, and not to `Prop`.
fn is_of_types(context: &mut Context, sort: &Term) -> Result<bool, Error> {
    let reduced = reduce_with(context, sort).probed()?;

    Ok(reduced.is_some_and(
        |reduced| matches!(&*reduced, Subterm::Sort(sort) if sort.quality != Quality::Prop),
    ))
}

/// Whether `this` and `that`, two monads as functions of their value ([`monad_of`]), are two: compared whole, conversion tells them apart whatever is still open ([`differ`]).
///
/// **So a lift is inserted only where a program was refused.** Two monads conversion tells apart stand in no one bind, and two it does not, a part of one still open among them, are left to the bind, which settles the part or refuses it.
pub fn monads_differ(context: &mut Context, this: &Term, that: &Term) -> Result<bool, Error> {
    let binder = context.fresh(None);
    let former = Term::func_type([(binder, Term::type_ground())], Term::type_ground());

    differ(context, &former, this, that).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::convert_exhausted(this.clone(), that.clone(), refusal)
        })
    })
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

/// Record the types an auto-lift stands between, for the report on a missing embedding — see [`EmbeddingSite`].
fn note_embedding_site(context: &mut Context, wrapped: &Lowered, site: EmbeddingSite) {
    let Some(extent) = wrapped.extent() else {
        return;
    };
    context.note_embedding_site(extent, site);
}

/// `action`, whatever its form, in a region whose weak-head type is `region`, elaborated by itself once and handed on to stand in its place ([`Context::handed_on`]), wrapped in `Monad/lift` where it is an action of a monad ([`is_action`]) that is not the region's ([`monads_differ`]): `None` where the region's monad is not read ([`monad_of`]), and the action is checked in it as written. Nothing is rolled back but the comparison: the action is elaborated once whichever way it is decided.
///
/// **One whose type is still open at its head ([`flexible`]) is handed on as well**, as `Monad/pure(1)` is, of type `?M(Nat)`: it is no action of another monad yet, so nothing wraps it, and the bind holds its type to the region's, which solves the monad as reading the action there would.
///
/// **One whose type has a head that is neither that nor a monad's ([`MonadHead`]) is read again**, at the region's monad, since that may say more of the action than its own type does: a `match` whose type is stuck on what it matches is of the region's monad arm by arm ([`held_to_the_region`]).
fn elaborated_action(
    context: &mut Context,
    action: &Lowered,
    region: &Term,
    written_region: &Term,
    fallback: Option<Extent>,
) -> Result<Option<Lowered>, Error> {
    let Some(here) = monad_of(context, region, &Term::type_ground())? else {
        return Ok(None);
    };
    let (elaborated, written_action) = elaborate(context, action, Mode::Infer)?;
    let type_ = reduce_with(context, &written_action)?;
    let handed = match MonadHead::of(context, &type_)?.is_some() || flexible(context, &type_) {
        true => context.handed_on(elaborated, written_action.clone()),
        false => held_to_the_region(context, elaborated, &here)?,
    };
    let handed = match action.extent().or(fallback) {
        Some(extent) => Lowered::placed(extent, embed(&handed)),
        None => embed(&handed),
    };
    // A value of no monad's type is handed on as it is, so the bind names it as a value, never as a lift.
    let own = match is_action(context, &type_)? {
        true => monad_of(context, &type_, &Term::type_ground())?,
        false => None,
    };
    let lifts = match own {
        Some(own) => monads_differ(context, &own, &here)?,
        None => false,
    };
    if !lifts {
        return Ok(Some(handed));
    }
    let wrapped = lift_wrapped(context, &handed, fallback);
    let site = EmbeddingSite {
        action: written_action,
        region: written_region.clone(),
    };
    note_embedding_site(context, &wrapped, site);
    Ok(Some(wrapped))
}

/// `action`, elaborated by itself at a type that says no monad, held to an action of `monad`, the region's, and handed on as that reading left it ([`Context::handed_on`]); where it is none, or where something of it still waits, `action` as it stands, for the bind to read in its turn and to refuse where the reader wrote it. A reading the budget stopped found out neither, and is the refusal.
///
/// **Read as a question is** ([`Context::with_oracle`]), being asked what comes of a term already elaborated: its places were told where it was written, and an answer about one of its parts is every equal part's. What elaboration built is a graph, a type a `let` settled at among it or a proof the prover wrote, and read outside a question it is read as its tree, a shared part once for each path to it.
fn held_to_the_region(context: &mut Context, action: Term, monad: &Term) -> Result<Term, Error> {
    let sort = context.universes_mut().fresh_sort();
    let answered = context.fresh_hole_metavar(sort, action.extent());
    let due = reduce_with(context, &Term::apply(monad.clone(), [answered]))?;

    let mark = context.solution_mark();
    let read = context.with_oracle(|context| check(context, &embed(&action), due.clone()));
    if read.is_err() {
        context.rollback_solutions(mark);
    }
    context.end_solutions(mark);

    Ok(match read.probed()? {
        Some(held) => context.handed_on(held, due),
        None => action,
    })
}

/// Elaborate an infix operator ([`LoweredInfix`]) as a concept method call, or `&&` and `||` at `Bool` as the match they are there ([`connective`]). Both operands are checked at a fresh operand-type metavar `?T`, which the operator awaits as a call awaits its implicits: an expected result type pins it for an operator whose method returns its operand type, where the operator has a meaning there, an operand that is no literal pins it from its own type, and a literal read while it is open waits for it. So `1 + flt` resolves to `Flt` whichever side the literal is on, and literals nothing pins take their default together where the operator completes.
///
/// Dispatch is then **one path**: every other operator desugars to a projection of a witness of its `/std/ops` concept ([`SyntaxRegistry::operator_method`](curios_surface::SyntaxRegistry::operator_method)) — `a + b` ≙ `Add/add(a, b)`, intrinsics included, resolved by the same engine that fills `use` slots (so `no witness of Add(Point)` is the single error vocabulary, and what an operator means at a type is entirely a question of which witnesses exist). `!=` projects `Eql`'s `eql` and hands it to `/std`'s `Bool/not` ([`OperatorSyntax::not`](curios_surface::OperatorSyntax::not)), read as a name a program writes is, so an item that writes `!=` is elaborated after it. Every result type is read from the declaration. The node never survives elaboration; witness projections over the statically-known intrinsic witnesses collapse back to bare `Intrinsic` code in the backend (`Add(Nat)` to `NatAdd`, `Eql(Nat)` to `NatEql`: see the codegen parity tests).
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
    if let Some(method) = &method
        && method.returns_operand(&operand_type)
        && let Mode::Check(expected) = &mode
    {
        // No operand would do at a type the operator has no meaning at, so none is held to it, and the operator is refused for what it comes to where nothing is expected.
        if means_nothing_at(
            context,
            &concept_name,
            method,
            &operand_type,
            expected,
            term,
        )? {
            return Err(out_of_place(context, method, &operand_type, expected, term));
        }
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

    // The type is asked once the first operand is read, since the second is read by what the first comes out as. One nothing has said by then leaves the operator the call it is at any other type, though the second should say `Bool`.
    if let Some(settles) = infix.op.settled_by()
        && let Subterm::Intrinsic(Intrinsic::BoolType) = &*reduce_with(context, &operand_type)?
    {
        let joined = connective(context, infix.op, &left, settles, |context| {
            elaborate(context, &infix.right, operand(1)).map(|(right, _)| right)
        })?;
        if let Mode::Check(expected) = &mode {
            expect_as(context, term, &operand_type, expected)?;
        }

        return Ok((joined, operand_type));
    }

    let right = match elaborate(context, &infix.right, operand(1)) {
        Ok((right, _)) => right,
        // Any slot's, and not the operand's own alone: a literal of the first operand, however deep, waits for the type the second gives, and is refused here at the slot it fills.
        Err(refused) if refused.refuses_a_slot() => {
            return Err(operand_refused(context, method.as_ref(), refused, term));
        }
        Err(refused) => return Err(refused),
    };

    // The registry entry was absent — report it now that the operand type has structure to name.
    let Some(method) = method else {
        let head = Term::unwrap_or_clone(reduce_with(context, &operand_type)?);
        return Err(Error::operator_undefined(
            infix.op.symbol().to_string(),
            head,
        ));
    };

    // The witness goal is resolved where it stands, as an omitted `use` argument is that nothing after it can say more of: it resolves, parks on a flex operand type, or defers to a later witness registration, and a definite miss reports `no witness of Add(Point)` — the single operator error vocabulary. Both operands are read by now, and no part of an operator names a dictionary, so resolution is the one source the slot has and nothing is left for it to wait on.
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
        MethodForm::Negated => {
            let not = Global::Authored(context.syntax().operator.not.qualifier());
            let Some((negation, _)) = reference(context, not, term.extent())? else {
                return Err(context.unbound_name(not));
            };
            Term::apply(negation, [applied])
        }
    };

    if let Mode::Check(expected) = &mode {
        expect_as(context, term, &result_type, expected)?;
    }

    Ok((rebuilt, result_type))
}

/// Whether the operator of `method`, a method of `concept` that answers its operands' type, is known to have no meaning at `expected`: no witness answers its goal there, whatever the operands are.
///
/// **Asked of the type's head first.** The whole question is rolled back, which drops what was elaborated and remembered since, so it is put only where no witness is declared at the head, and not of a type still open. One left open, or refused, is no answer: the operator asks it again with its operands read.
fn means_nothing_at(
    context: &mut Context,
    concept: &Global,
    method: &InfixMethod,
    operand_type: &Term,
    expected: &Expectation,
    term: &Lowered,
) -> Result<bool, Error> {
    let reduced = reduce_with(context, &expected.type_)?;
    let declared = HeadKey::of_whnf(&reduced)
        .is_some_and(|head| context.witness_declared(concept, &WitnessKey::from([head])));
    if declared || stuck_on_metavar(context, &reduced) {
        return Ok(false);
    }
    let found = context.asking(|context| {
        expect_as(context, term, operand_type, expected)?;

        resolve_witness(context, &method.goal, Some(&method.provenance), term)
    });

    Ok(matches!(found, Ok(Resolution::NoMatch)))
}

/// What refuses the operator `term` at `expected`, a type it is known to have no meaning at ([`means_nothing_at`]): what refuses it where nothing is expected, or else that what it comes to there is not of that type.
///
/// **It is refused whatever it comes to.** One type may stand below another, as a sort does below one of a higher level, and the operator have a meaning at the first and none at the second: the witness missing at the second is told then.
fn out_of_place(
    context: &mut Context,
    method: &InfixMethod,
    operand_type: &Term,
    expected: &Expectation,
    term: &Lowered,
) -> Error {
    let stood = elaborate(context, term, Mode::Infer)
        .and_then(|(_, type_)| expect_as(context, term, &type_, expected))
        .and_then(|()| expect_as(context, term, operand_type, expected));

    match stood {
        Err(refused) => refused,
        Ok(()) => meaningless(context, method, term),
    }
}

/// That no witness of the concept of `method` is declared at its operands' type, told at the operator `term`.
fn meaningless(context: &mut Context, method: &InfixMethod, term: &Lowered) -> Error {
    let site = term.extent();

    no_witness_error(context, &method.goal, &method.provenance, site.as_ref()).at_opt(site)
}

/// What refuses the operator `term` whose second operand's reading is refused, `refused`, against the type of a slot: that no witness of the operator's concept is declared at its operands' type, where none is, since no operand would do there, and `refused` otherwise.
fn operand_refused(
    context: &mut Context,
    method: Option<&InfixMethod>,
    refused: Error,
    term: &Lowered,
) -> Error {
    let Some(method) = method else {
        return refused;
    };

    match resolve_witness(context, &method.goal, Some(&method.provenance), term) {
        Ok(Resolution::NoMatch) => meaningless(context, method, term),
        Ok(Resolution::Solved(_) | Resolution::Flex | Resolution::Poisoned) | Err(_) => refused,
    }
}

/// Check a lambda against an expected function type, matching the lambda's own binders to the expected telescope's slots by the alignment rule ([`align()`]) and inserting every hidden — implicit or witness — slot no binder was written for: the lambda-side counterpart of hidden-argument insertion at a call.
///
/// The marks decide the whole match before a domain is read: the plain binders are the explicit slots, in order, and between two of them the hidden binders written are the first of their run. The walk then visits the expected slots in order. A slot a binder was written for consumes it — the written domain (a hole when the annotation was omitted, or the annotation itself) is unified against the expected domain via `expect` — and a hidden slot with none is bound to a fresh variable at the expected domain.
///
/// **The body reads a parameter at the type expected of it, and at its annotation where that type is still open**, a metavariable standing anywhere in it that a part of the call yet to be read solves. The two are then held equal ([`equate`]): beneath a type already known an annotation may stand lower, as one a solver built from a smaller instance does, and the body reads the parameter at the known type; where the annotation is what the body reads, it must be that type.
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
    // A result is its author's to write where the function's type is written out beside it, and not where a name stands for one.
    let stated = expectation.stated && matches!(&*expectation.type_, Subterm::FuncType(_));
    let reduced_expected = reduce_with(context, &expectation.type_)?;
    let ft = match Term::unwrap_or_clone(reduced_expected) {
        Subterm::FuncType(ft) => ft,
        Subterm::Metavar(_) => return park_checking(context, term, &expectation),
        reduced => {
            return Err(pending(
                context,
                [&expectation.type_, &reduced.into()],
                |reporting, [expected, reduced]| {
                    Error::not_a_function_type(
                        resolved_for_display(reporting, &expected),
                        resolved_for_display(reporting, &reduced),
                    )
                },
            )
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
            let (name, read) = match fill {
                // A binder was written for this slot. Unify the *rebuilt* written annotation against the expected domain (`expect` reduces both sides; an omitted annotation is a hole `check` births and `expect` solves to the expected domain).
                Fill::Written(_) => {
                    let Entry {
                        domain: w_domain, ..
                    } = written
                        .entry()
                        .expect("the alignment matched a written binder to this slot");
                    let open = states_a_type(&w_domain) && context.any_unsolved([&e_domain]);
                    let w_domain = check_is_sort(context, &w_domain)?.0;
                    let due = Expectation::annotation(e_domain.clone());
                    match open {
                        true => equate(context, term, &w_domain, &due)?,
                        false => expect_as(context, term, &w_domain, &due)?,
                    }
                    let place = written_place(written.label());
                    let name = written.advance_labelled(|label| context.fresh_from(label));
                    context.open_site(place, &w_domain, Binding::Slot);
                    match open {
                        true => (name, w_domain),
                        false => (name, e_domain.clone()),
                    }
                }
                // A hidden slot no binder was written for: a real fresh bound variable, checked at the expected domain.
                Fill::Implicit | Fill::Witness => (context.fresh(None), e_domain.clone()),
            };
            // Under the *expected* slot's mark, so a `use` slot joins the witness scope and resolution in later domains and the body finds it there.
            context.enter(&name, &read, *slot);
            expecting.advance(Term::free_var(&name));
            domains.push((*slot, name, e_domain));
        }

        let body = written.body().expect("a cursor past every entry");
        let output = expecting.body().expect("a cursor past every entry");
        context.open_body(stated.then(|| output.clone()));
        check(context, &body, output)
    })?;

    // Materialized before the binders close over it, as a block's bindings are: the capture then walks the body in its own size, not each committed occurrence's spine.
    let body = zonk_solved_term_metas(context, &body);

    Ok((Term::func_marked(domains, body), expected))
}

/// Synthesize a function type from a lambda's own domain annotations — the mirror of `elaborate_func_type`. Without an expected type no binders can be inserted, so the lambda's written plicity sequence is already canonical: the walk keeps each written mark, entering a `use` binder into the witness scope for later domains and the body, and the synthesized `FuncType`/rebuilt `Func` both carry exactly that sequence. A domain that stays an unconstrained hole (the bare `(x) => …` sugar, or `(x : _)`) offers nothing to synthesize from, so inference fails — unless `settle` carries the lambda term: no structure is coming from an expectation, the term that awaits its type having read its parts, or none having reached it, so the hole is replaced by a metavariable named after its binder ([`MetavarOrigin::Domain`](curios_core::MetavarOrigin)), pinned by the body or by whatever the settled type later unifies with, and reported by zonk as the parameter whose type was never determined when nothing ever pins it. The rebuilt lambda and its type share the same closed domains, so both stay de-Bruijn-correct.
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
            let (domain, sort) = check_is_sort(context, &domain)?;

            // A domain nothing pins is refused here rather than left to fail obscurely downstream — but only a silent hole is: a written `?` domain is the author asking what the domain is, and it rides on to zonk's report (`MetavarOrigin` states the rule). A lambda being settled instead admits the hole as a named domain metavariable, per the function's contract above.
            // It is asked of the domain as it stands and never of its reduct: a member of the group being checked reduces to its slot, a hole its group alone fills.
            let domain = match &*domain {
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
                        // The hole was checked at this sort a few lines up, so the metavariable named in its place is born at it.
                        let result = Term::from(Subterm::Sort(sort));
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
        context.open_body(None);
        walk(context, telescope, plicities, settle, &mut domains)
    })?;

    Ok((
        Term::func_marked(domains.clone(), body),
        Term::func_type_marked(domains, output),
    ))
}
