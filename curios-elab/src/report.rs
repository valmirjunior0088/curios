//! A report is built where it is reported: an error holds what reading the context gives of the terms it shows, and what reducing them gives — each as its reader can write it, the specialized report the error stands for — is built where the refusal stands.
//!
//! **What a raise holds is what reading the context gives.** Substituting the solutions that have landed, giving a waiting numeral its default and settling qualities each read the context, and a raise does them ([`pending`]), with the frames it was raised on held (`Context::hold_frames`). Showing a side as its reader can write it and asking which specialized report a mismatch stands for reduce, which spends a declaration's budget, mints its identities and warms its caches: they are done where a report is made, standing on the frames the raise held ([`Error::shown`]). An error raised under a bracket that rolls back, and thrown away there, costs its declaration nothing past reading.
//!
//! **The two sides of the line are two types.** A display is built in a [`Reporting`], which only this module makes, at the places a report is made: where a refusal stands, before what its attempt wrote is undone ([`Error::shown`]), where the drain keeps a conversion for the report a written goal gets ([`obligation_shown`]), and where a goal's report is made ([`goal_shown`]). A raise holds a `Context` and no `Reporting`, so it holds what it shows and builds nothing.
//!
//! Why, and what the peers do, is the crate README's decision, *A refusal's report is built where the refusal stands*.

#[cfg(test)]
mod tests;

use {
    super::{
        Answer, Beside, Context, CutShort, CycleMember, Error, Escaping, Expectation, Given,
        HYPOTHESES_PART, HeldFrames, LINT_ALLOWANCE, Look, Mode, MonadHead, Parted, Passage,
        Problem, Rejected, Relation, Reported, RouteStep, Sides, Unasked, answered, applied_head,
        contracted_at_head, contracted_redexes, decided_sort_of, differ, elaborate, equal_by_law,
        holes, is_action, is_prop, locals_outside_spines, matched_on, may_embed, monad_of,
        monads_differ, normalize, normalize_for, numeral_default, parted, passages, quality_of,
        reached_by_name, read_outside_spines, reduce_forced, settle_qualities, slot_of,
        stuck_on_metavar, takes_alone, unfolded_with, watched, writes_operation, written,
        written_monad, zonk_solved_term_metas,
    },
    curios_common::{Plicity, Qualifier, recurse},
    curios_core::{
        Advance, Apply, Bound, Build, Cases, Enter, Entry, Exhaustion, Field, Free, Func, FuncType,
        Global, HeadKey, Instance, Intrinsic, Match, Mention, Metavar, MetavarOrigin, Nat, Proj,
        Quality, ReduceError, Sequence, Sort, Struct, Subterm, Term, Traverse, Universes, Var,
        Variant, Visit, instantiate_universes,
    },
    curios_rules::{By, Undescended},
    curios_surface::{
        InModule, Lowered, Method, Node, Spelling, SyntaxRegistry, Transient, carrier_former,
        embed, operation_declared, syn_call, written_operator,
    },
    std::{
        collections::{BTreeMap, HashMap, HashSet},
        fmt, mem,
        ops::{ControlFlow, Deref, DerefMut},
    },
};

/// The context a report is built in: the elaboration's own, entered only where a report is made, so a display spends, mints and caches where a refusal stands.
pub struct Reporting<'r, 's>(&'r mut Context<'s>);

impl<'s> Deref for Reporting<'_, 's> {
    type Target = Context<'s>;

    fn deref(&self) -> &Context<'s> {
        self.0
    }
}

impl<'s> DerefMut for Reporting<'_, 's> {
    fn deref_mut(&mut self) -> &mut Context<'s> {
        self.0
    }
}

impl<'s> Reporting<'_, 's> {
    /// [`Context::retracting`], of work that makes a part of the report.
    pub(crate) fn retracting<R>(&mut self, work: impl FnOnce(&mut Reporting<'_, 's>) -> R) -> R {
        self.0.retracting(|context| work(&mut Reporting(context)))
    }
}

/// How a pending report is built, out of what its raise held.
type Deferred = Box<dyn for<'r, 's> FnOnce(&mut Reporting<'r, 's>) -> Error>;

/// A report its raise did not build: what it shows, held as reading the context gave it, the frames it was raised on, and how it is built, standing on those frames, where it is reported (`Error::shown`).
pub struct Pending {
    frames: HeldFrames,
    build: Deferred,
}

impl fmt::Debug for Pending {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_struct("Pending").finish_non_exhaustive()
    }
}

impl Pending {
    /// This report with `more` made of what it builds.
    pub(crate) fn then(self, more: impl FnOnce(Error) -> Error + 'static) -> Self {
        let Self { frames, build } = self;

        Self {
            frames,
            build: Box::new(move |reporting| more(build(reporting))),
        }
    }
}

/// A report showing `terms`, each held as reading the context gives it ([`held`]) and handed to `build` where the report is made, standing on the frames the context stands on now.
pub fn pending<const N: usize>(
    context: &mut Context,
    terms: [&Term; N],
    build: impl for<'r, 's> FnOnce(&mut Reporting<'r, 's>, [Term; N]) -> Error + 'static,
) -> Error {
    let terms = terms.map(|term| held(context, term));
    let frames = context.hold_frames();

    Error::Pending(Box::new(Pending {
        frames,
        build: Box::new(move |reporting| build(reporting, terms)),
    }))
}

/// A mismatch between `this` and `that`, the sides of a conversion about `term`, with what the conversion said beside it: the report [`display_mismatch`] chooses, built where it is reported. `given` is what `term` elaborated to, where the raise has it in hand: the report reads it, with `term`, for what was given in the place of what was expected ([`with_given`]).
pub fn mismatch(
    context: &mut Context,
    term: &Lowered,
    given: Option<&Term>,
    this: &Term,
    that: &Term,
    beside: Option<Beside>,
) -> Error {
    let types = Sides {
        inferred: this.clone(),
        expected: that.clone(),
        annotation: false,
    };

    mismatch_of(context, term, given, &types, None, false, beside)
}

/// [`mismatch`] of `term`, whose type is `inferred`, with the type `expectation` holds: the report names the slot that type is of, and says where the arms of a match alone state it.
pub fn mismatch_at(
    context: &mut Context,
    term: &Lowered,
    given: Option<&Term>,
    inferred: &Term,
    expectation: &Expectation,
    beside: Option<Beside>,
) -> Error {
    let types = Sides {
        inferred: inferred.clone(),
        expected: expectation.type_.clone(),
        annotation: expectation.annotation,
    };

    mismatch_of(
        context,
        term,
        given,
        &types,
        None,
        expectation.among_arms,
        beside,
    )
    .checked_as(expectation.site.as_ref())
}

/// [`mismatch`] of the two `types` a comparison about `term` began from, refused once it had waited: `waited` is the part of them that did, and `beside` what its conversion said beside it. The report is the one the comparison would have had at once, and `waited` is where the two differ should asking them again not tell.
pub fn mismatch_waited(
    context: &mut Context,
    term: &Lowered,
    types: &Sides,
    waited: &Problem,
    beside: Option<Beside>,
) -> Error {
    mismatch_of(context, term, None, types, Some(waited), false, beside)
}

/// The report of [`mismatch`], of [`mismatch_at`] and of [`mismatch_waited`].
///
/// **A type written of a parameter is no value's** ([`Sides::annotation`]), so of one held to another nothing is said of how the one is had from the other: `(x: Nat) => x + 1` where a function of a `Str` is due gives no `Nat` for `Nat/to_str` to take.
fn mismatch_of(
    context: &mut Context,
    term: &Lowered,
    given: Option<&Term>,
    types: &Sides,
    waited: Option<&Problem>,
    among_arms: bool,
    beside: Option<Beside>,
) -> Error {
    let Sides {
        inferred: this,
        expected: that,
        annotation,
    } = types;
    let annotation = *annotation;
    let term = term.clone();
    let given = given.map(|given| held(context, given));
    // A written `Sort` is told from the sort it was solved to only before qualities settle, so the sides are held unsettled as well.
    let sides = [
        zonk_solved_term_metas(context, this),
        zonk_solved_term_metas(context, that),
    ];
    // What waited, and whether it names a binder the comparison opened on the way there, which nobody wrote.
    let part = waited.map(|problem| {
        let part = [&problem.this, &problem.that];
        let opened = part.iter().any(|side| problem.binders.names_one_in(side));

        (part.map(|side| held(context, side)), opened)
    });
    let beside = held_beside(context, beside);
    let module = context.island().copied();

    pending(context, [this, that], move |reporting, [this, that]| {
        let compared = match &part {
            Some(([here, there], _)) => [here, there],
            None => [&this, &that],
        };
        let of = (!annotation).then_some(&term);
        let report = display_mismatch(reporting, of, module.as_ref(), &sides, &this, &that);
        let part = match &part {
            Some(([here, there], false)) => Some([here, there]),
            _ => None,
        };
        let (report, route) = with_parting(reporting, report, [&this, &that], part);
        let report = match of {
            Some(term) => with_given(reporting, report, term, given.as_ref(), [&this, &that]),
            None => report,
        };
        let report = said_beside(reporting, report.among_arms(among_arms), beside);
        // What tells of something else than two types has its own say of why, and so has a pair a law makes one.
        if !matches!(report, Error::TypeMismatch { .. }) || report.parted_by_law() {
            return report;
        }

        let mut look = Look::new(reporting);
        let stop = match &route {
            Some(route) => look.along(route),
            None => compared.into_iter().find_map(|side| look.of(side)),
        };
        match stop {
            Some(stop) => Error::Stopped {
                stopped: Box::new(stop.told(reporting, &[&this, &that])),
                error: Box::new(report),
            },
            None => report,
        }
    })
}

/// `report` saying what was given in the place of what was expected ([`given_instead`]), what proves the claim a proof by computing was refused at ([`proved_otherwise`]), or the function that makes the one of the other ([`made`]), where it is a mismatch of two types: a report of another kind tells of something else.
fn with_given(
    reporting: &mut Reporting,
    mut report: Error,
    term: &Lowered,
    elaborated: Option<&Term>,
    sides: [&Term; 2],
) -> Error {
    if let Error::TypeMismatch {
        inferred: shown,
        given,
        ..
    } = &mut report
    {
        *given = at_its_case(reporting, elaborated, sides[1])
            .or_else(|| given_instead(reporting, term, elaborated, shown.held(), sides))
            .or_else(|| proved_otherwise(reporting, term, sides[1]))
            .or_else(|| made(reporting, elaborated, sides));
    }

    report
}

/// That `elaborated` is the value an arm around is on, where the type it was declared at is the one `expected` ([`Given::AtItsCase`]). That type is kept by a name a match binds above itself, or its author did, which stands for the value (`Scrutinee::named_above`).
fn at_its_case(
    reporting: &mut Reporting,
    elaborated: Option<&Term>,
    expected: &Term,
) -> Option<Given> {
    let Subterm::Var(var) = &**elaborated? else {
        return None;
    };
    let local = *var.as_free()?;
    reporting.refinement_of(&local)?;
    let declared = reporting
        .local_binders()
        .filter(|(name, _)| {
            reporting.definition_body(name).is_some_and(
                |body| matches!(&**body, Subterm::Var(var) if var.as_free() == Some(&local)),
            )
        })
        .map(|(_, type_)| type_.clone())
        .collect::<Vec<_>>();

    declared
        .iter()
        .any(|type_| of_one_type(reporting, type_, expected))
        .then(|| Given::AtItsCase(Box::new(Reported::from(Term::free_var(&local)))))
}

/// What `term` is in the place of what was expected ([`Given`]), `inferred` and `expected` being the two types a comparison told apart, `shown` the first as the report shows it, and `elaborated` what the term came to where its caller had it in hand.
///
/// The type expected of a term is itself what was given where `inferred` is a sort, an action's answer is of it where `inferred` is its monad at `expected`, a value is what the action due answers where `expected` is an `Io` at `inferred`, a call answers one where `inferred` is a function's ([`uncalled`]), and a constructor holds one of it where `inferred` is a family at `expected` ([`holding`]). Each is so where the two are not apart, whatever is still open ([`differ`]): `Eq()(a, b)` against an `Eq` whose arguments nothing has solved is not. A comparison the budget refuses tells nothing.
fn given_instead(
    reporting: &mut Reporting,
    term: &Lowered,
    elaborated: Option<&Term>,
    shown: &Term,
    [inferred, expected]: [&Term; 2],
) -> Option<Given> {
    let sort = match &**shown {
        Subterm::Sort(Sort {
            quality: Quality::Prop,
            level: _,
        }) => Some(Given::Proposition),
        Subterm::Sort(_) => Some(Given::Type),
        _ => None,
    };
    if sort.is_some() {
        let elaborated = elaborated?;
        let apart =
            reporting.asking_comparison(|context| differ(context, inferred, elaborated, expected));

        return sort.filter(|_| apart == Ok(false));
    }

    let [text, character] = literal_carriers(reporting);
    if matches!(&**term, Node::Core(Subterm::Struct(literal)) if literal.name == text) {
        let expected = reduce_forced(reporting, expected.clone()).ok()?;

        return matches!(&*expected, Subterm::StructType(type_) if type_.name == character)
            .then_some(Given::Text);
    }

    let called = uncalled(reporting, elaborated, [inferred, expected]);
    if called.is_some() {
        return called;
    }

    if reporting.holds_an_io(inferred) {
        return answers(reporting, inferred, expected).then_some(Given::Action);
    }

    let held = holding(reporting, inferred, |reporting, held| {
        of_one_type(reporting, held, expected)
    });
    if held.is_some() {
        return held;
    }

    // The operation of the language that makes an `Io` of a value, where its reader has a name for it: a library's own actions are made by what the library states.
    let due = reduce_forced(reporting, expected.clone()).ok()?;
    let Subterm::Intrinsic(Intrinsic::IoType(answer)) = &*due else {
        return None;
    };
    // A function is a value to make an `Io` of only where the `Io` due answers one: anywhere else it is a call not finished, which the operation would leave as it was. The `Io` a `!` asks for says nothing of its answer.
    if is_function(reporting, inferred) && !is_function(reporting, answer) {
        return None;
    }
    let pure = Intrinsic::io_pure(inferred.clone(), inferred.clone());
    let pure = operation_declared(&pure, &reporting.syntax())
        .filter(|pure| reporting.reader_writes(pure))?;

    answers(reporting, expected, inferred).then_some(Given::Answer(pure))
}

/// That what was given is a function, and what was expected is what a call of it answers ([`called_for`]).
///
/// Nothing is said where a function was expected, which the two types tell better, nor where the type expected is open at its head, since a call of any function answers one of those.
fn uncalled(
    reporting: &mut Reporting,
    elaborated: Option<&Term>,
    [inferred, expected]: [&Term; 2],
) -> Option<Given> {
    let function = elaborated?;
    let due = reduce_forced(reporting, expected.clone()).ok()?;
    if matches!(&*due, Subterm::FuncType(_)) || stuck_on_metavar(reporting, &due) {
        return None;
    }

    called_for(reporting, [function, inferred], |context, answer| {
        differ(context, &Term::type_ground(), answer, expected) == Ok(false)
    })
}

/// The call of `function`, of the type `type_`, whose answer was wanted where the function was given ([`Given::Uncalled`]): with the function, whose call is then written out, where its caller writes no argument of it. `None` where `type_` is no function's, and where what a call answers, each parameter filled by a hole, is not what is `wanted`.
pub fn called_for(
    reporting: &mut Reporting,
    [function, type_]: [&Term; 2],
    wanted: impl FnOnce(&mut Context, &Term) -> bool,
) -> Option<Given> {
    let type_ = reduce_forced(reporting, type_.clone()).ok()?;
    let Subterm::FuncType(FuncType { telescope }) = &*type_ else {
        return None;
    };
    let answers = reporting.asking_comparison(|context| {
        let (_, answer) = holes(context, telescope);

        wanted(context, &answer)
    });
    if !answers {
        return None;
    }
    let takes_written = telescope.marks().contains(&Plicity::Explicit);

    Some(Given::Uncalled(
        (!takes_written).then(|| Box::new(Reported::from(function.clone()))),
    ))
}

/// Whether `type_` is a function's, reduced.
fn is_function(reporting: &mut Reporting, type_: &Term) -> bool {
    matches!(
        reduce_forced(reporting, type_.clone()).as_deref(),
        Ok(Subterm::FuncType(_))
    )
}

/// Whether nothing tells the types `this` and `that` apart, whatever is still open ([`differ`]). A comparison the budget refuses tells nothing, so it is no.
fn of_one_type(reporting: &mut Reporting, this: &Term, that: &Term) -> bool {
    let apart =
        reporting.asking_comparison(|context| differ(context, &Term::type_ground(), this, that));

    apart == Ok(false)
}

/// That the claim `expected` is proved, where `term` is a proof by computing alone, `Eq/refl()` ([`Given::Computed`]): what fills an omitted bound proves it where the refusal stands, so the call that asks for that is written in its place. Such a proof compares two values as they compute and reads no fact of them, and that is what a match gives: under `match wrap(n) | some(w)`, `w` is `n` by the arm and not by computing.
///
/// Asked of a proof that stands in the text, since the advice is what to write in its place: one the prover wrote to try has none, and asking of it would ask the prover for what it is trying.
///
/// Asked as [`made`] is, and on a lint's allowance for each of the two that spend: the last step of the procedure, which alone reads what a matched value says of its indices, has a part of what the question has ([`HYPOTHESES_PART`]). One that ran out says nothing.
fn proved_otherwise(reporting: &mut Reporting, term: &Lowered, expected: &Term) -> Option<Given> {
    let syntax = reporting.syntax();
    let refl = Global::Authored(syntax.equality.refl.authored());
    let prove = Global::Authored(syntax.entailment.prove.authored());
    let offered = is_call_of(term, &refl)
        && term.extent().is_some()
        && reporting.proof_may_apply(&prove)
        && reporting.reader_writes(&prove);
    if !offered {
        return None;
    }

    reporting.reporting(|context| {
        context.aside(HYPOTHESES_PART * LINT_ALLOWANCE, |context| {
            let follows = matches!(answered(context, expected), Some(Answer::Follows(_)));

            (follows && !context.is_spent()).then_some(Given::Computed(prove))
        })
    })
}

/// Whether `term` is a call of `name`, as its author wrote it.
fn is_call_of(term: &Lowered, name: &Global) -> bool {
    let Node::Core(Subterm::Apply(Apply { head, .. })) = &**term else {
        return false;
    };

    matches!(&**head, Node::Transient(Transient::Name(called)) if called == name)
}

/// The one function that takes a value of the first of `sides` to the second, the type due ([`Given::Made`]): asked as a report's own judgment, so what it needs of a declaration that has not finished is no need of the attempt's, and on a lint's allowance ([`LINT_ALLOWANCE`]), since a program is refused for the cost of what refused it. **One that ran out names nothing**: a function it could not ask to the end is no function that does not fit, so the one it has left is not the only one.
///
/// **Where a function of the reader's own unit may be the one, the question waits** ([`Given::Unasked`]): one that has not elaborated has no type to read, so what was found would move with the order the declarations elaborate in. It is put again once each has finished ([`made_by_own`]).
fn made(reporting: &mut Reporting, elaborated: Option<&Term>, sides: [&Term; 2]) -> Option<Given> {
    naming(reporting, |reporting| {
        let between = between(reporting, sides)?;

        match between.due.1.own.is_empty() && between.held.1.own.is_empty() {
            true => making(reporting, elaborated, sides, between),
            false => unasked(reporting, elaborated, sides),
        }
    })
}

/// [`made`], of a question that waited for every declaration of the unit to finish: asked in the state the refused declaration was attempted in, which alone knows the two types.
pub fn made_by_own(context: &mut Context, question: &Unasked) -> Option<Given> {
    let Unasked {
        inferred,
        expected,
        value,
    } = question;
    let sides = [inferred, expected];

    naming(&mut Reporting(context), |reporting| {
        let between = between(reporting, sides)?;

        making(reporting, value.as_ref(), sides, between)
    })
}

/// What `ask` names, as [`made`] asks it: nothing where it ran out.
fn naming(
    reporting: &mut Reporting,
    ask: impl FnOnce(&mut Reporting) -> Option<Given>,
) -> Option<Given> {
    reporting.reporting(|context| {
        context.aside(LINT_ALLOWANCE, |context| {
            let named = context.with_frame(|context| ask(&mut Reporting(context)));

            named.filter(|_| !context.is_spent())
        })
    })
}

/// The question of a function from the first of `sides` to the second, left until every declaration of the unit has finished: the two types, and the value where it stands written ([`is_at_hand`]). `None` where a type names a local, and a value that names one is left out: a local is known on the frames of the refusal, which are let go of with it.
fn unasked(
    reporting: &mut Reporting,
    elaborated: Option<&Term>,
    [inferred, expected]: [&Term; 2],
) -> Option<Given> {
    if inferred.has_local_free() || expected.has_local_free() {
        return None;
    }
    let value = elaborated
        .filter(|value| !value.has_local_free() && is_at_hand(reporting, value))
        .cloned();

    Some(Given::Unasked(Box::new(Unasked {
        inferred: inferred.clone(),
        expected: expected.clone(),
        value,
    })))
}

/// The two types a function is looked for between, each by its head with what the reader writes of its module ([`beside_type`]).
struct Between {
    held: (HeadKey, InModule),
    due: (HeadKey, InModule),
}

/// [`Between`] of `sides`, the type of the value given and the type due: `None` where either is a proposition or an action, or has no head yet, and where the two have one head.
fn between(reporting: &mut Reporting, [inferred, expected]: [&Term; 2]) -> Option<Between> {
    let held = head_of_values(reporting, inferred)?;
    let due = head_of_values(reporting, expected)?;
    if held == due {
        return None;
    }
    let [held, due] = [held, due].map(|head| {
        let beside = beside_type(reporting, &head);

        (head, beside)
    });

    Some(Between { held, due })
}

/// [`made`], in a frame of its own. A conversion stands in the module of the narrower of its two types, so both modules are asked, by type alone and never by a name:
///
/// - of the type due, each function that takes the value given and nothing else its caller writes ([`takes_alone`]);
/// - of the type held, the same, and only where one there goes back, from the type due to the one held or to one holding it. That module states what may be asked of its values as well, `Set/length` among it, and a conversion has its two directions in one module.
///
/// The module of a type is read as its reader writes it, a function it takes from a file of its own among the rest ([`Context::in_module_of`]).
///
/// Each is read once, by the type its call on the value has with nothing due of it ([`called_alone`]): it answers the type due, or a type holding a value of it ([`holding`]), as `Path/try_to_str` does a text. One that answers the type due is named where it is the only one and its call is accepted on the value itself, for which a local stands: several are the reader's choice, and one with a bound left open is no way across alone. Where there is none to name, one that answers a type holding it is, where it is the only one. Nothing is asked where either type is a proposition or an action, or has no head yet, nor where the two have one head.
///
/// **One that takes every value is not named beside one that answers a type holding it.** The second says that some value has none, so the first answers something else for those: `Str/of_bytes_lossy` a mark in the place of what is no text, and `Json/Number/exponent` a part of the number, where `Str/try_of_bytes` and `Json/Number/try_to_int` say so. One whose bound this value proves answers for this value, and is named ahead of both. So is a constructor of the type due, which keeps the value whole and answers nothing else for any: `Json/str` for a text, beside a `Json/decode` that reads one.
///
/// **The value is read and never computed** ([`is_at_hand`]): one that computes is asked as any value of its type is, so a call is told of the function that takes every value, where the number it comes to would prove a bound.
///
/// **A function of the reader's own unit is one of its module's as the library's are**, asked with the others where a type of the program's own stands beside it, and one that was refused is in no module by then ([`made`]).
fn making(
    reporting: &mut Reporting,
    elaborated: Option<&Term>,
    [inferred, expected]: [&Term; 2],
    Between {
        held: (held, beside_held),
        due: (due, beside_due),
    }: Between,
) -> Option<Given> {
    let elaborated = elaborated.filter(|value| is_at_hand(reporting, value));
    let given = reporting.fresh(None);
    match elaborated {
        Some(value) => reporting.define_assuming(&given, inferred, value),
        None => reporting.assume(&given, inferred),
    }
    // Any value of either type, of which nothing is known.
    let any = reporting.fresh(None);
    reporting.assume(&any, inferred);
    let returned = reporting.fresh(None);
    reporting.assume(&returned, expected);

    let mut asked = beside_due.declarations().collect::<Vec<_>>();
    let goes_back = beside_held.declarations().any(|function| {
        let back = called_alone(reporting, function, &due, &returned);

        back.is_some_and(|Called { answer, .. }| {
            of_one_type(reporting, &answer, inferred) || holds_one(reporting, &answer, inferred)
        })
    });
    if goes_back {
        let further = beside_held
            .declarations()
            .filter(|function| !asked.contains(function))
            .collect::<Vec<_>>();
        asked.extend(further);
    }

    let mut whole = Vec::new();
    let mut holding_one = Vec::new();
    for function in &asked {
        let Some(Called { answer, accepted }) = called_alone(reporting, *function, &held, &given)
        else {
            continue;
        };
        if of_one_type(reporting, &answer, expected) {
            whole.push((*function, accepted));
        } else if accepted && holds_one(reporting, &answer, expected) {
            holding_one.push((*function, answer));
        }
    }
    let named = match whole.as_slice() {
        [(function, true)] => {
            let takes_every = !holding_one.is_empty()
                && !constructs(reporting, &due, function)
                && called_alone(reporting, *function, &held, &any)
                    .is_some_and(|call| call.accepted);

            (!takes_every).then(|| (*function, expected.clone()))
        }
        [] | [(_, false)] => None,
        _ => return None,
    };
    let (function, answer) = match (named, holding_one.as_slice()) {
        (Some(named), _) => named,
        (None, [one]) => one.clone(),
        (None, _) => return None,
    };
    // A value the raise had not in hand is a local no reader writes.
    if elaborated.is_none() && answer.mentions_free(&given) {
        return None;
    }

    Some(Given::Made(Box::new(Passage::new(
        Term::instance(function, Universes::default()),
        resolved_for_display(reporting, &answer),
    ))))
}

/// Whether what `value` is stands written: a number, a truth value, a text or a character, or a local nothing defines, each under any name that stands for it.
fn is_at_hand(context: &Context, value: &Term) -> bool {
    let mut value = value.clone();
    let mut passed = Vec::new();
    while !passed.contains(&value)
        && let Some(named) = value_of(context, &value)
    {
        passed.push(mem::replace(&mut value, named));
    }

    match &*value {
        Subterm::Var(var) => var.as_free().is_some(),
        Subterm::Intrinsic(Intrinsic::Nat(number)) => number.to_natural().is_some(),
        Subterm::Intrinsic(
            Intrinsic::Int(_) | Intrinsic::Flt(_) | Intrinsic::Byte(_) | Intrinsic::Bool(_),
        ) => true,
        Subterm::Struct(literal) => is_spelled(literal),
        _ => false,
    }
}

/// What `type_` is headed by, where it is a type whose values a function takes to another type's: `None` for a proposition, for an action, whose answer a `!` hands over, and for a type with no head yet.
fn head_of_values(reporting: &mut Reporting, type_: &Term) -> Option<HeadKey> {
    let reduced = reduce_forced(reporting, type_.clone()).ok()?;
    let head = HeadKey::of_whnf(&reduced)?;
    if reporting.holds_an_io(&reduced) || !matches!(is_prop(reporting, &reduced), Ok(false)) {
        return None;
    }

    Some(head)
}

/// Whether `function` is a constructor of the family `head` keys on.
fn constructs(context: &Context, head: &HeadKey, function: &Global) -> bool {
    let HeadKey::Nominal(family) = head else {
        return false;
    };

    context
        .constructed(function)
        .is_some_and(|constructed| constructed.family == *family)
}

/// What stands in the module of the type `head` keys on ([`Context::in_module_of`]), of what the reader writes. None for a tuple, which has no name.
fn beside_type(context: &mut Context, head: &HeadKey) -> InModule {
    let former = match head {
        HeadKey::Nominal(name) => Some(*name),
        carrier => carrier_former(&context.syntax(), carrier),
    };
    let Some(former) = former else {
        return InModule::default();
    };
    let beside = context.in_module_of(&former);

    beside.kept(|function| context.reader_writes(function))
}

/// Whether one constructor of the type `answer` holds a value of the type `part` ([`holding`]).
fn holds_one(reporting: &mut Reporting, answer: &Term, part: &Term) -> bool {
    holding(reporting, answer, |reporting, held| {
        of_one_type(reporting, held, part)
    })
    .is_some()
}

/// A call of a function on one value ([`called_alone`]).
struct Called {
    /// The type of the call.
    answer: Term,
    /// Whether it is accepted as it is written: no, where a bound of it is left for its author to prove.
    accepted: bool,
}

/// The call of `function` on `value`, of the type `family` heads, where it takes that alone ([`takes_alone`]), read at the type it answers. `None` where it is refused, and where the value leaves a part of what it answers open: `Parse/fail` takes a text to a parser of any type, which says of none that it is the one made. Nothing of the reading is left behind.
fn called_alone(
    reporting: &mut Reporting,
    function: Global,
    family: &HeadKey,
    value: &Free,
) -> Option<Called> {
    let mut answer = None;
    let mut whole = false;
    let verdict = reporting.asking(|context| {
        context.with_frame(|context| {
            let head = Lowered::written(function);
            if !takes_alone(context, &head, family)? {
                return Ok(());
            }
            let call = Lowered::apply(head, vec![Lowered::free_var(value)]);
            let (call, type_) = elaborate(context, &call, Mode::Infer)?;
            whole = !context.leaves_open(&call)?;
            if !context.any_unsolved([&type_]) {
                answer = Some(zonk_solved_term_metas(context, &type_));
            }

            Ok(())
        })
    });
    let accepted = match verdict {
        Ok(()) => whole,
        Err(error) if error.is_undecided() => false,
        Err(_) => return None,
    };

    answer.map(|answer| Called { answer, accepted })
}

/// The constructor of the family `type_` is that holds a value of the type due ([`Given::Holding`]), where exactly one does: one whose one plain part is of a type the family takes as a parameter, as `some(A)` of an `Option(A)` is, and that parameter, reduced, is one `due` answers for.
///
/// **It is read off the declaration, and off a parameter alone.** A program's own family is read as the library's is. A part whose type the declaration writes itself is one case of what the family means, as a text is of a `Json`, where one at a parameter is what whoever wrote the type put there. `None` where a `match` may not take the part out: a family its reader cannot open ([`opens`]), a proposition, and one that takes an index, which may rule the constructor out; and where the parameter is still open.
pub fn holding(
    reporting: &mut Reporting,
    type_: &Term,
    due: impl Fn(&mut Reporting, &Term) -> bool,
) -> Option<Given> {
    let reduced = reduce_forced(reporting, type_.clone()).ok()?;
    let Subterm::InductType(family) = &*reduced else {
        return None;
    };
    if !family.indices.is_empty()
        || !opens(reporting, &family.name)
        || is_prop(reporting, &reduced).ok()?
    {
        return None;
    }
    let declaration = reporting.induct_decl(&family.name)?.clone();
    let declared = declaration.at(&family.universes);
    // Each parameter a name of its own, so that a part written at one is told from a part whose type is what the parameter stands for here.
    let names = family
        .params
        .iter()
        .map(|_| reporting.fresh(None))
        .collect::<Vec<_>>();
    let parameters = names.iter().map(Term::free_var).collect::<Vec<_>>();

    let mut constructors = Vec::new();
    for tag in declaration.constructor_order() {
        let payload = declared.payload(tag, &parameters)?.ok()?;
        let mut cursor = payload.cursor();
        let mut plain = Vec::new();
        while let Some(Entry { mark, domain, .. }) = cursor.entry() {
            cursor.advance_fresh(|hint| reporting.fresh(hint));
            if mark == Plicity::Explicit {
                plain.push(domain);
            }
        }
        let [part] = plain.as_slice() else {
            continue;
        };
        let held = names
            .iter()
            .zip(&family.params)
            .find(|(name, _)| matches!(&**part, Subterm::Var(var) if var.as_free() == Some(*name)));
        let Some((_, held)) = held else {
            continue;
        };
        let held = reduce_forced(reporting, held.clone()).ok()?;
        if !stuck_on_metavar(reporting, &held) && due(reporting, &held) {
            constructors.push(tag.as_string());
        }
    }

    match constructors.len() {
        1 => constructors.pop().map(Given::Holding),
        _ => None,
    }
}

/// Whether `action` is an action a `!` sequences and what it answers is of the type `answer`, in the sense of [`given_instead`]: the two are not told apart.
fn answers(reporting: &mut Reporting, action: &Term, answer: &Term) -> bool {
    let Ok(reduced) = reduce_forced(reporting, action.clone()) else {
        return false;
    };
    // A structure over an `Io` whose `Monad` nothing declares is no action a `!` sequences.
    if !matches!(is_action(reporting, &reduced), Ok(true)) {
        return false;
    }
    let apart = reporting.asking_comparison(|context| {
        let monad = monad_of(context, &reduced, &Term::type_ground()).ok()??;
        let answering = Term::apply(monad, [answer.clone()]);

        differ(context, &Term::type_ground(), action, &answering).ok()
    });

    apart == Some(false)
}

/// A solution refused because it would carry a binder out of its scope, where no mismatch stands for it: the report [`escaping_binder`] makes, built where it is reported.
pub fn escaped(context: &mut Context, escaping: Escaping) -> Error {
    let Escaping {
        metavar,
        candidate,
        binder,
    } = escaping;

    pending(context, [&candidate], move |reporting, [candidate]| {
        escaping_binder(
            reporting,
            Escaping {
                metavar,
                candidate,
                binder,
            },
        )
    })
}

/// `report` with where the comparison of the two types `sides` parted ([`parting`]), and the route that comparison took to where it was refused, where it is a mismatch of the two: a report of another kind tells of something else. Where the comparison, asked again, tells no such pair, it is where `part`, what of it had waited, parts, or `part` itself.
fn with_parting(
    reporting: &mut Reporting,
    mut report: Error,
    sides: [&Term; 2],
    part: Option<[&Term; 2]>,
) -> (Error, Option<Vec<RouteStep>>) {
    let Error::TypeMismatch { parted, .. } = &mut report else {
        return (report, None);
    };
    let mut route = refused_again(reporting, By::sort(), Relation::Below, sides);
    let mut found = route
        .as_ref()
        .and_then(|route| parting(reporting, sides, route));
    if let (None, Some(part)) = (&found, part) {
        let waited = refused_again(reporting, By::Lookup, Relation::Equal, part);
        found = waited
            .as_ref()
            .and_then(|route| parting(reporting, part, route))
            .or_else(|| shown_apart(reporting, part, Vec::new()));
        route = route.or(waited);
    }
    *parted = found.map(Box::new);

    (report, route)
}

/// The route of the comparison of `sides` by `by` at `relation`, asked again ([`parted`]): `None` where the second asking is not refused, and where the budget refuses it, which the report says of itself ([`Error::shown`]).
fn refused_again(
    reporting: &mut Reporting,
    by: By,
    relation: Relation,
    [this, that]: [&Term; 2],
) -> Option<Vec<RouteStep>> {
    parted(reporting, by, relation, this, that).ok()?
}

/// Where the comparison of `sides` that took `route` parted beneath what was written. The route is followed down, outermost first, while no step brings a body its pair above did not hold ([`opens_a_body`]), which is a definition's and nobody's writing, and no pair that shows one is stated ([`shows_a_body`]): a side a step reduced to another former ([`same_former`]) is taken as it was reduced, and the definition it was a call of counts as unfolded beside that pair; one a step opened counts beside the pair it opened it to pose, the next step's. Each side is read at its head ([`held_at_head`]). A side that was a definition's name is taken as what it is defined as too ([`defined_as`]), between the name and what that reduced to. A call written by an operator is taken as it is written where computing it only moved its numbers, and beneath one no pair is stated that holds what it does not ([`left_of`]): `n < 2` comes to `n <= 1`, which nobody wrote. Beneath a value its reader writes whole ([`is_whole`]) lies its representation, and a pair there is taken as the values it is read off, where it is ([`read_back`]). Of the pairs on the way, the deepest whose sides name no binder the comparison opened, neither of them a text or a character that comes to no literal, as one built over a variable, and which its reader writes as each is shown ([`resolved_for_display`]). `None` where no pair on the way is one its reader writes: the report states what it has.
fn parting(reporting: &mut Reporting, sides: [&Term; 2], route: &[RouteStep]) -> Option<Parted> {
    let spelling = Spelling::new(&reporting.syntax());
    let mut candidates = Vec::new();
    let mut unfolded = Vec::new();
    let mut above = sides.map(|side| held_at_head(reporting, side));
    // Whether each side still holds a body its reader wrote, which a pair that is stated may show.
    let mut wrote = above.each_ref().map(|side| shows_a_body(&spelling, side));
    // Which side of the pair above a step reduced to it.
    let mut reduced_above = [false; 2];
    // The declaration of the outermost value written whole whose representation the pair lies in.
    let mut beneath = None;
    // The call written by an operator, or the number written out, that each side was last computed from.
    let mut calls: [Option<Term>; 2] = [None, None];
    for step in route {
        let posed = [&step.this, &step.that].map(|side| held_at_head(reporting, side));
        let reduced = match &step.reduced {
            Some(reduced) => reduced.each_ref().map(|side| held_at_head(reporting, side)),
            None => posed.clone(),
        };
        if opens_a_body(&posed, &above) {
            break;
        }
        beneath = match beneath {
            Some(_) if goes_on_from_fields(reporting, &posed, &above) => None,
            None => reads_a_whole(reporting, &posed, &above),
            outermost => outermost,
        };
        let states = |pair: &[Term; 2], wrote: [bool; 2], calls: &[Option<Term>; 2]| {
            !pair.iter().any(|side| step.binders.names_one_in(side))
                && (0..2).all(|side| wrote[side] || !shows_a_body(&spelling, &pair[side]))
                && (0..2).all(|side| {
                    calls[side]
                        .as_ref()
                        .is_none_or(|call| left_of(call, &pair[side]) == Left::Whole)
                })
        };
        let stated = match &beneath {
            Some(whole) => read_back(reporting, whole, &posed),
            None => Some(posed.clone()),
        };
        if let Some(stated) = stated
            && states(&stated, wrote, &calls)
        {
            candidates.push((stated, unfolded.clone()));
        }
        // A side posed as the reduct above it stands is that reduct still.
        let came = [0, 1].map(|side| {
            (reduced_above[side] && posed[side] == above[side])
                || !same_former(&posed[side], &reduced[side])
        });
        let left = [0, 1].map(|side| match came[side] {
            true => left_computing(reporting, &spelling, [&posed[side], &reduced[side]]),
            false => None,
        });
        for side in (0..2).filter(|&side| came[side]) {
            calls[side] = left[side].map(|_| posed[side].clone());
        }
        // A call whose computing only moved its numbers is told as it is written.
        let came = [0, 1].map(|side| came[side] && left[side] != Some(Left::Renumbered));
        let pair = [0, 1].map(|side| match came[side] {
            true => reduced[side].clone(),
            false => posed[side].clone(),
        });
        if opens_a_body(&pair, &above) {
            break;
        }
        let defined = [0, 1].map(|side| match beneath.is_none() && came[side] {
            true => defined_as(reporting, &spelling, &posed[side]),
            false => None,
        });
        if defined.iter().any(Option::is_some) {
            let mut passed = unfolded.clone();
            let pair = [0, 1].map(|side| match &defined[side] {
                Some((defined, names)) => {
                    for name in names {
                        if !passed.contains(name) {
                            passed.push(name.clone());
                        }
                    }

                    defined.clone()
                }
                None => posed[side].clone(),
            });
            if states(&pair, wrote, &calls) {
                candidates.push((pair, passed));
            }
        }
        for side in (0..2).filter(|&side| came[side]) {
            if let Some(name) =
                unfolded_name(reporting, &spelling, &posed[side], Some(&reduced[side]))
                && !unfolded.contains(&name)
            {
                unfolded.push(name);
            }
        }
        if beneath.is_none() && came != [false; 2] && states(&pair, wrote, &calls) {
            candidates.push((pair.clone(), unfolded.clone()));
        }
        beneath = beneath.or_else(|| pair.iter().find_map(|side| whole_of(reporting, side)));
        // A definition the step opened posed the pair beneath it, which the pair it opened it in still calls.
        for side in (0..2).filter(|&side| step.opened[side]) {
            if let Some(name) = unfolded_name(reporting, &spelling, &pair[side], None)
                && !unfolded.contains(&name)
            {
                unfolded.push(name);
            }
        }
        for side in 0..2 {
            wrote[side] &= shows_a_body(&spelling, &pair[side]);
        }
        for side in 0..2 {
            if step.opened[side] {
                calls[side] = None;
            } else if beneath.is_none() && calls[side].is_none() && is_number(&pair[side]) {
                calls[side] = Some(pair[side].clone());
            }
        }
        above = pair;
        reduced_above = came;
    }
    // Two numbers a law holds equal are what parted, wherever inside them the comparison stopped: the innermost such pair, since the ones around it are equal by it. Where the report's budget ends ahead of the answer the pair is told as apart, which it is.
    let by_law = candidates.iter().rev().find_map(|(pair, unfolded)| {
        let numbers = one_by_law(reporting, pair.each_ref())?;

        Some((numbers.map(Term::clone), unfolded))
    });
    if let Some((pair, unfolded)) = by_law
        && let Some(parted) = shown_apart(reporting, pair.each_ref(), unfolded.clone())
    {
        let syntax = reporting.syntax();
        let law = [syntax.entailment.prove, syntax.equality.subst].map(Reported::declaration);
        return Some(Parted {
            law: Some(law),
            ..parted
        });
    }
    while let Some((pair, unfolded)) = candidates.pop() {
        if let Some(parted) = shown_apart(reporting, pair.each_ref(), unfolded) {
            return Some(parted);
        }
    }

    None
}

/// The two numbers a law makes one that all of what tells `pair` apart comes to: `pair` itself, or the first such arguments of two calls of one head whose every other argument is the same or such a pair too. A body the head opens to is nobody's writing, so nothing beneath the calls says what they were called with.
fn one_by_law<'t>(reporting: &mut Reporting, pair: [&'t Term; 2]) -> Option<[&'t Term; 2]> {
    let mut equal = |[this, that]: [&Term; 2]| equal_by_law(reporting, this, that).unwrap_or(false);
    if equal(pair) {
        return Some(pair);
    }
    let [Subterm::Apply(this), Subterm::Apply(that)] = pair.map(|side| &**side) else {
        return None;
    };
    if this.head != that.head || this.params().count() != that.params().count() {
        return None;
    }
    let apart = this
        .params()
        .zip(that.params())
        .filter(|(this, that)| this != that)
        .map(|(this, that)| [this, that])
        .collect::<Vec<_>>();

    match apart.iter().all(|arguments| equal(*arguments)) {
        true => apart.first().copied(),
        false => None,
    }
}

/// `pair` as where a comparison parted, with the definitions `unfolded` on the way there, where its reader writes both sides ([`reader_writes`]) and neither is a text or a character that comes to no literal.
fn shown_apart(reporting: &mut Reporting, pair: [&Term; 2], unfolded: Vec<Term>) -> Option<Parted> {
    let shown = pair.map(|side| resolved_for_display(reporting, side));
    let unspelled = shown
        .iter()
        .any(|side| comes_to_no_literal(reporting, side));
    let writes =
        !unspelled && reader_writes(reporting, &shown[0]) && reader_writes(reporting, &shown[1]);

    writes.then(|| Parted {
        pair: shown.map(Reported::from),
        unfolded: unfolded.into_iter().map(Reported::from).collect(),
        law: None,
    })
}

/// What `side` is defined as, where it is a definition's name and no call of one, beside each name passed on the way there, a definition that is another's name standing for what that one is: its author's writing, where what it reduces to may be nobody's.
fn defined_as(
    reporting: &mut Reporting,
    spelling: &Spelling,
    side: &Term,
) -> Option<(Term, Vec<Term>)> {
    let mut defined = side.clone();
    let mut passed = Vec::new();
    while let Some(name) = unfolded_name(reporting, spelling, &defined, None)
        && !passed.contains(&name)
        && let Some(value) = value_of(reporting, &defined)
    {
        passed.push(name);
        defined = held_contracted(reporting, &value);
    }

    (!passed.is_empty()).then_some((defined, passed))
}

/// The value of the definition `term` names, a local's or a declaration's at the instance it is named at, where it names one.
fn value_of(context: &Context, term: &Term) -> Option<Term> {
    match &**term {
        Subterm::Var(var) => context.definition_body(var.as_free()?).cloned(),
        Subterm::Instance(Instance { name, universes }) => {
            instantiate_universes(context.value_at(name, universes)?, universes).ok()
        }
        _ => None,
    }
}

/// The two structures a literal spells: a text, `"…"`, and a character, `'…'`.
pub fn literal_carriers(context: &Context) -> [Global; 2] {
    let syntax = context.syntax();

    [syntax.string.string, syntax.character.character]
        .map(|carrier| Global::Authored(carrier.authored()))
}

/// Whether the representation the declaration `name` gives, a structure's or a family's, is open where the reader stands ([`Context::closed_representation`]), so that they write a literal of it, read a field off one and take a constructor apart. A declaration the report's scope does not hold is one it cannot say they open.
fn opens(context: &Context, name: &Global) -> bool {
    context
        .struct_decl(name)
        .map(|decl| decl.rep_public)
        .or_else(|| context.induct_decl(name).map(|decl| decl.rep_public()))
        .is_some_and(|rep_public| !context.closed_representation(name, rep_public))
}

/// Whether the reader writes a value of the declaration `name` whole, so that a report takes none apart for them: a text or a character, which a literal spells, and a value of a representation they cannot open ([`opens`]).
pub fn is_whole(context: &Context, name: &Global) -> bool {
    literal_carriers(context).contains(name) || !opens(context, name)
}

/// The declaration `term` is a value of, where it is one its reader writes whole ([`is_whole`]), a structure or a constructor applied.
fn whole_of(context: &Context, term: &Term) -> Option<Global> {
    match &**term {
        Subterm::Struct(Struct { name, .. }) | Subterm::Variant(Variant { name, .. }) => {
            is_whole(context, name).then_some(*name)
        }
        _ => None,
    }
}

/// What `term` is a field read of, where that is of a declaration whose values its reader writes whole ([`is_whole`]), with the declaration and the field's place.
fn field_read<'t>(context: &Context, term: &'t Term) -> Option<(&'t Term, Global, usize)> {
    match &**term {
        Subterm::Proj(Proj {
            head,
            field: Field::Struct(name, place),
        }) if is_whole(context, name) => Some((head, *name, *place)),
        _ => None,
    }
}

/// `pair`, which lies in the representation of a value of `whole`, as the two values it is read off, which its reader writes: two reads of one field as what they are read of, and a text's bytes or a character's code as its literal ([`literal_of`]), against such a read or another literal. `None` of any other pair, a number a closed structure holds among them, and of one read off one value twice.
fn read_back(reporting: &mut Reporting, whole: &Global, pair: &[Term; 2]) -> Option<[Term; 2]> {
    let reads = pair.each_ref().map(|side| {
        field_read(reporting, side).map(|(of, name, place)| (of.clone(), (name, place)))
    });
    let constant = (*whole, 0);
    let back = match reads {
        [Some((this, field)), Some((that, other))] if field == other => [this, that],
        [Some((this, field)), None] if field == constant => {
            [this, literal_of(reporting, whole, &pair[1])?]
        }
        [None, Some((that, field))] if field == constant => {
            [literal_of(reporting, whole, &pair[0])?, that]
        }
        [None, None] => [
            literal_of(reporting, whole, &pair[0])?,
            literal_of(reporting, whole, &pair[1])?,
        ],
        _ => return None,
    };

    (back[0] != back[1]).then_some(back)
}

/// The text or the character of `whole` whose first field is `constant`, bytes that spell a text or a code a character has: what a literal of it builds.
fn literal_of(reporting: &mut Reporting, whole: &Global, constant: &Term) -> Option<Term> {
    let [text, character] = literal_carriers(reporting);
    let spells = match &**constant {
        Subterm::Intrinsic(Intrinsic::Bytes(bytes)) => {
            *whole == text && String::from_utf8(bytes.to_bytes()).is_ok()
        }
        Subterm::Intrinsic(Intrinsic::Nat(code)) => {
            *whole == character
                && code
                    .to_natural()
                    .and_then(|code| u32::try_from(&code).ok())
                    .is_some_and(|code| char::from_u32(code).is_some())
        }
        _ => false,
    };
    if !spells {
        return None;
    }
    let certified = syn_call(reporting.syntax().proof.true_qed, []);
    let (certified, _) = reporting
        .with_oracle(|context| elaborate(context, &certified, Mode::Infer))
        .ok()?;

    Some(Term::struct_(
        *whole,
        Vec::<Term>::new(),
        [constant.clone(), certified],
    ))
}

/// Whether `side`, as a report shows it, is a text or a character that comes to no literal, as one built over a variable: a structure of the library's making, which its reader did not write.
fn comes_to_no_literal(context: &Context, side: &Term) -> bool {
    match &**side {
        Subterm::Struct(built) => {
            literal_carriers(context).contains(&built.name) && !is_spelled(built)
        }
        _ => false,
    }
}

/// The declaration a side of `pair` reads a field of, off the same side of `above`, where its reader writes its values whole ([`is_whole`]): what a comparison poses of two names of a structure's type, or of two calls, which no value shows.
fn reads_a_whole(context: &Context, pair: &[Term; 2], above: &[Term; 2]) -> Option<Global> {
    (0..2).find_map(|side| {
        field_read(context, &pair[side])
            .and_then(|(of, name, _)| (*of == above[side]).then_some(name))
    })
}

/// Whether `pair` is what the two field reads of `above` are read of ([`field_read`]): a comparison goes on so from two stuck reads, out of the representation the fields are of.
fn goes_on_from_fields(context: &Context, pair: &[Term; 2], above: &[Term; 2]) -> bool {
    (0..2).all(|side| field_read(context, &above[side]).is_some_and(|(of, _, _)| *of == pair[side]))
}

/// Whether a side of `pair` holds a body the same side of `above` does not: one an unfolding brought, which nobody wrote where the comparison was asked. The match an operator of `Bool`'s unfolds to ([`joins`]) is none, whether or not it can be shown: what its operands part at was written.
fn opens_a_body(pair: &[Term; 2], above: &[Term; 2]) -> bool {
    (0..2).any(|side| holds_a_body(&pair[side], joins) && !holds_a_body(&above[side], joins))
}

/// Whether `term`, stated as it stands, shows its reader a body: a match a report writes by an operator ([`written_operator`]) shows none.
fn shows_a_body(spelling: &Spelling, term: &Term) -> bool {
    holds_a_body(term, |match_| {
        written_operator(&embed(match_), spelling).is_some()
    })
}

/// Whether `term` is a match on a truth value that `&&`, `||` or `!=` unfolds to, by the arms it answers outright.
fn joins(term: &Term) -> bool {
    let Subterm::Match(Match {
        cases: Cases::Bool {
            false_case,
            true_case,
        },
        ..
    }) = &**term
    else {
        return false;
    };

    matches!(
        [false_case, true_case].map(|arm| arm.as_bool()),
        [Some(false), _] | [_, Some(true)] | [Some(true), Some(false)]
    )
}

/// Whether `term` holds a lambda, a `match` other than one `reads` answers for, or a `let`, each node read once, since a term is a graph.
fn holds_a_body(term: &Term, reads: impl Fn(&Term) -> bool) -> bool {
    term.try_walk(
        &mut HashSet::new(),
        |seen, node| {
            if !seen.insert(node.identity()) {
                return ControlFlow::Continue(Enter::Skip(()));
            }
            match &**node {
                Subterm::Match(_) if reads(node) => ControlFlow::Continue(Enter::Descend),
                Subterm::Func(_) | Subterm::Match(_) | Subterm::Let(_) => ControlFlow::Break(()),
                Subterm::Sort(_)
                | Subterm::FuncType(_)
                | Subterm::Apply(_)
                | Subterm::TupleType(_)
                | Subterm::Tuple(_)
                | Subterm::InductType(_)
                | Subterm::StructType(_)
                | Subterm::Proj(_)
                | Subterm::Instance(_)
                | Subterm::Var(_)
                | Subterm::Metavar(_)
                | Subterm::Intrinsic(_)
                | Subterm::Struct(_)
                | Subterm::Variant(_) => ControlFlow::Continue(Enter::Descend),
            }
        },
        |_, _, _| (),
    )
    .is_break()
}

/// What is left of a call written by an operator in a term that computing it led to, the least changed first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Left {
    /// Its parts and its numbers, under operations of `/sys`.
    Whole,
    /// Its parts, and a number it does not hold, which arithmetic came to.
    Renumbered,
    /// Something it does not hold: computing it opened a definition, or built a value.
    Nothing,
}

/// What of `call` is left in `term`.
fn left_of(call: &Term, term: &Term) -> Left {
    if call.mentions_term(term) {
        return Left::Whole;
    }
    let Subterm::Intrinsic(operation) = &**term else {
        return Left::Nothing;
    };
    // What a list or a run of bytes comes to is a value its reader reads.
    if Sequence::of(operation).is_some() {
        return Left::Nothing;
    }
    recurse(|| match operation {
        Intrinsic::Nat(Nat::Succ(count, rest)) if !Nat::is_zero(rest) => {
            let count = Term::intrinsic(Intrinsic::Nat(Nat::new(count.clone())));
            left_of(call, &count).max(left_of(call, rest))
        }
        Intrinsic::Nat(_) => Left::Renumbered,
        operation => operation
            .operands()
            .into_iter()
            .map(|operand| left_of(call, operand))
            .max()
            .unwrap_or(Left::Renumbered),
    })
}

/// Whether `term` is a `Nat` written out.
fn is_number(term: &Term) -> bool {
    matches!(&**term, Subterm::Intrinsic(Intrinsic::Nat(number)) if number.to_natural().is_some())
}

/// What is left of `posed`, a call written by an operator, in `reduced`, an operation it was computed to that is still to be computed. `None` where it came to a value, as `2 + 3` to `5`, or to anything the call does not hold.
fn left_computing(
    reporting: &mut Reporting,
    spelling: &Spelling,
    [posed, reduced]: [&Term; 2],
) -> Option<Left> {
    let Subterm::Intrinsic(operation) = &**reduced else {
        return None;
    };
    if is_number(reduced)
        || (operation.operands().is_empty())
        || !matches!(&**posed, Subterm::Apply(_))
    {
        return None;
    }
    let left = left_of(posed, reduced);

    (left != Left::Nothing && written_operator(&written(reporting, posed), spelling).is_some())
        .then_some(left)
}

/// Whether reducing `posed` to `reduced` left it the former it was: a call or a projection that reduced is another term, an operation of `/sys` the operation it was, and any other node a node of its kind.
fn same_former(posed: &Term, reduced: &Term) -> bool {
    match (&**posed, &**reduced) {
        (Subterm::Intrinsic(posed), Subterm::Intrinsic(reduced)) => {
            mem::discriminant(posed) == mem::discriminant(reduced)
        }
        (Subterm::Apply(_) | Subterm::Proj(_) | Subterm::Instance(_), _) => posed == reduced,
        (posed, reduced) => mem::discriminant(posed) == mem::discriminant(reduced),
    }
}

/// Whether `call` is the call an `a != b` elaborates to, asked of it as a report writes it ([`written()`]), since the `==` it negates is a call of the carrier's witness until then.
fn negates_by_operator(reporting: &mut Reporting, spelling: &Spelling, call: &Term) -> bool {
    let not = Global::Authored(reporting.syntax().operator.not.authored());

    matches!(&**applied_head(call), Subterm::Instance(instance) if instance.name == not)
        && written_operator(&written(reporting, call), spelling).is_some()
}

/// The definition `call` is a call of, where reaching `reached` from it unfolded that definition — `reached` being `None` where a step opened it — named as a report writes it: a local definition by its variable, and a declaration by its instance where it is one a program defines: no family, structure or constructor, whose unfolding is what it names, no operation of the language, by its declaration in `/sys` or by the one that stands for it ([`BoundedSyntax`](curios_surface::BoundedSyntax)), and no witness, which no path its reader writes names, nor what a report writes by an operator, as it does the `Bool/not` of an `a != b`. A call `reached` still is a call of was not unfolded.
fn unfolded_name(
    context: &mut Reporting,
    spelling: &Spelling,
    call: &Term,
    reached: Option<&Term>,
) -> Option<Term> {
    if negates_by_operator(context, spelling, call) {
        return None;
    }
    let instance = match &**applied_head(call) {
        Subterm::Var(var) => {
            let local = var.as_free()?;
            if reached.is_some_and(|reached| {
                matches!(&**applied_head(reached), Subterm::Var(still) if still.as_free() == Some(local))
            }) {
                return None;
            }
            // Asked only of a head the step took apart, whose definition reduction found.
            return context
                .definition_body(local)
                .map(|_| Term::from(Subterm::Var(Var::free(*local))));
        }
        Subterm::Instance(instance) => instance,
        _ => return None,
    };
    let Global::Authored(name) = instance.name else {
        return None;
    };
    if reached.is_some_and(|reached| {
        matches!(&**applied_head(reached), Subterm::Instance(still) if still.name == instance.name)
    }) {
        return None;
    }
    let made = context.constructed(&instance.name).is_some()
        || context.induct_decl(&instance.name).is_some()
        || context.struct_decl(&instance.name).is_some();
    let SyntaxRegistry { roots, bounded, .. } = context.syntax();
    let operation = name.scope().is_within(&Qualifier::from([roots.sys]))
        || bounded.operation(&instance.name).is_some();

    (!made && !operation).then(|| Term::instance(instance.name, Universes::default()))
}

/// The member `name` of the group being elaborated as a report names it: a witness, which has no name a reader knows, by the type its declaration states.
fn member_named(context: &Context, name: &Global) -> CycleMember {
    match (
        context.is_witness_declaration(name),
        context.written_assumption(name),
    ) {
        (true, Some(type_)) => CycleMember::Witness {
            name: *name,
            type_: Box::new(type_.clone().into()),
        },
        _ => CycleMember::Named(*name),
    }
}

/// The refusal of a recursion not shown to end, for `undescended` where the check found why, whose member `member`, at `type_`, answers a type of which no value was found: told of what it answers past its parameters, each standing for itself.
pub fn no_value(
    context: &mut Context,
    member: &Global,
    type_: &Term,
    tying: Option<&Term>,
    short: CutShort,
    undescended: Option<Undescended>,
) -> Error {
    let (parameters, answer) = past_parameters(context, type_);
    let tying = tying.and_then(|inhabitant| value_stated(inhabitant, &parameters));

    Error::NoValue {
        member: member_named(context, member),
        chosen: parameters
            .iter()
            .any(|parameter| answer.mentions_free(parameter)),
        answer: Box::new(answer.into()),
        tying: tying.map(|value| Box::new(value.into())),
        short,
        undescended: undescended.map(Box::new),
    }
}

/// `error`, met while a value was looked for of what `member` at `type_` answers, told with what the budget was spent on where it is a budget's ([`Error::SoughtValue`]).
pub fn sought_value(context: &mut Context, member: &Global, type_: &Term, error: Error) -> Error {
    if !error.is_exhausted() {
        return error;
    }
    let (_, answer) = past_parameters(context, type_);

    Error::SoughtValue {
        member: member_named(context, member),
        answer: Box::new(answer.into()),
        error: Box::new(error),
    }
}

/// What `inhabitant` answers past `parameters`, its member's: `None` where it rests on the carrier of an effect, which no arm could name, and where it is a function no lambda of its own takes them in.
fn value_stated(inhabitant: &Term, parameters: &[Free]) -> Option<Term> {
    let Subterm::Func(Func { telescope }) = &**inhabitant else {
        unreachable!("an inhabitant is a function literal over the carriers it rests on");
    };
    let mut value = telescope.cursor().body()?;
    let mut left = parameters;
    while !left.is_empty() {
        let Subterm::Func(Func { telescope }) = &*value else {
            return None;
        };
        let (taken, past) = left.split_at_checked(telescope.len())?;
        let taken = taken.iter().map(Term::free_var).collect::<Vec<_>>();
        let answered = telescope.open(&taken.iter().collect::<Vec<_>>());
        value = answered;
        left = past;
    }

    Some(value)
}

/// The parameters of a member at `type_`, and what it answers past them.
fn past_parameters(context: &mut Context, type_: &Term) -> (Vec<Free>, Term) {
    let mut parameters = Vec::new();
    let mut answer = type_.clone();
    while let Subterm::FuncType(FuncType { telescope }) = &*answer {
        let mut cursor = telescope.cursor();
        while cursor.entry().is_some() {
            parameters.push(cursor.advance_fresh(|hint| context.fresh(hint)));
        }
        let past = cursor.body().expect("a cursor past every entry");
        answer = past;
    }

    (parameters, answer)
}

/// `beside` with a rejected candidate held as reading the context gives it, so its report shows the solutions that had landed where the mismatch was raised.
fn held_beside(context: &Context, beside: Option<Beside>) -> Option<Beside> {
    match beside {
        Some(Beside::Rejected(rejected)) => {
            let Rejected {
                metavar,
                candidate,
                error,
            } = *rejected;
            Some(Beside::Rejected(Box::new(Rejected {
                metavar,
                candidate: held(context, &candidate),
                error,
            })))
        }
        Some(Beside::Escaping(escaping)) => {
            let Escaping {
                metavar,
                candidate,
                binder,
            } = *escaping;
            Some(Beside::Escaping(Box::new(Escaping {
                metavar,
                candidate: held(context, &candidate),
                binder,
            })))
        }
        beside => beside,
    }
}

impl Error {
    /// This error with every report it holds built, each standing on the frames it was raised on: the reports a refusal shows, made where the refusal stands and before what its attempt wrote is undone, and settled for their reader after ([`Error::settled`]).
    ///
    /// **On a budget of its own**, and never on what its declaration has left: a declaration refused near the end of its budget is told as one refused at the start of it, and a report that spends its own says so ([`Error::ran_out`]). A refusal that is nothing but a spent budget's is built on what is left, which is nothing: what it shows is what the budget went on.
    pub(crate) fn shown(self, context: &mut Context) -> Self {
        if self.is_only_spent() {
            return self.built(context);
        }
        let (error, ran_out) = context.aside_whole(|context| {
            let error = self.built(context);

            (error, context.is_spent())
        });

        match ran_out {
            true => error.ran_out(),
            false => error,
        }
    }

    /// [`Error::shown`], on the budget in hand.
    fn built(self, context: &mut Context) -> Self {
        let mut error = match self {
            Self::Pending(pending) => {
                let Pending { frames, build } = *pending;
                return context
                    .standing_on(&frames, |context| {
                        let mut reporting = Reporting(context);
                        let report = build(&mut reporting);

                        resting(&mut reporting, report)
                    })
                    .built(context);
            }
            // Made below, of a refusal built already: read again, it would say twice what it stands on.
            Self::Stopped { .. } => return self,
            Self::ReportRanOut { error } => {
                return Self::ReportRanOut {
                    error: Box::new(error.built(context)),
                };
            }
            error => error,
        };
        error.rebuild_held(&mut |held| held.built(context));

        // A refusal is made ready once, so what a type it states stops at is told here whatever refused it. A mismatch of two is told of where their comparison stopped as it is built ([`mismatch_of`]), and what says more of another error states no type of its own. One a law answers for ([`Error::parted_by_law`]) is told of the law alone.
        let stated = match error.parted_by_law() {
            true => Vec::new(),
            false => error.stated_types().into_iter().cloned().collect(),
        };
        let mut reporting = Reporting(context);
        let stopped = stated.iter().find_map(|type_| {
            let stop = Look::new(&mut reporting).of(type_)?;

            Some(stop.told(&reporting, &[type_]))
        });
        match stopped {
            Some(stopped) => Self::Stopped {
                stopped: Box::new(stopped),
                error: Box::new(error),
            },
            None => error,
        }
    }
}

/// `term` as a goal's report shows it, as a refusal's report shows a side ([`resolved_for_display`]): a goal's scope, its type, its solution and a candidate's terms.
pub fn goal_shown(context: &mut Context, term: &Term) -> Term {
    resolved_for_display(&mut Reporting(context), term)
}

/// `term`, the bound a refusal is of or a type an arm's indices rule it out at, as the report says it was asked: as it is held, a call its reader may not write among its own, with every redex that unfolds no name contracted ([`held_contracted`]). What it comes to is said beside it, evaluated for that reader ([`evaluated_for_reader`]), so nothing is evaluated here. A law is stated over the methods its witness gives, each a function applied where the law calls it.
pub fn asked_shown(context: &mut Context, term: &Term) -> Term {
    held_contracted(&mut Reporting(context), term)
}

/// The two sides of a conversion the drain keeps for the report a written goal gets, in display form: a goal is always reported, so the drain is where its report is made.
pub fn obligation_shown(context: &mut Context, this: &Term, that: &Term) -> (Term, Term) {
    let mut reporting = Reporting(context);

    (
        resolved_for_display(&mut reporting, this),
        resolved_for_display(&mut reporting, that),
    )
}

/// `term` as reading the context gives it for a report: each metavariable parked numerals wait on shown at the default they would take, the solutions that have landed substituted and qualities settled. Tolerant: a metavariable still open spells `?` while every solved one beside it shows its value — the strict `zonk` would refuse the whole term on the first open hole, so one unsolved `f` would render `?(?)` where `?(double(p))` is known. Universe levels come through verbatim and the report's spelling erases them.
fn held(context: &Context, term: &Term) -> Term {
    let term = &numerals_at_their_default(context, term);

    settle_qualities(context, &read_for_a_reader(context, term))
}

/// `term` with the solutions that have landed substituted and each local nobody named that stands for a term, a scrutinee computed ahead of its match, read as that term, until it names none: the one spelling its author has for the local.
///
/// It comes to an end since a value names only what was bound ahead of it. A member of a recursive group is read by its own name: what it is defined as while its group is checked is its slot, which is filled with that name.
///
/// **Each name's value is read once**, after those its own value names, and written wherever the name stands. Read a layer at a time, the whole would be walked once for each name that stands inside another's value, and a proof that names a chain of conditions holds one for each.
pub fn read_through_unnamed(context: &Context, term: &Term) -> Term {
    read_through_unnamed_but(context, term, |_| false)
}

/// [`read_through_unnamed`], each local `keeps` answers left as its name.
pub fn read_through_unnamed_but(
    context: &Context,
    term: &Term,
    keeps: impl Fn(&Free) -> bool,
) -> Term {
    read_through(context, term, |name| match keeps(name) {
        true => None,
        false => unnamed_as(context, name),
    })
}

/// `term` by what its reader has for each local that is none of theirs: one nobody named that stands for a term ([`read_through_unnamed`]), and one a function elaboration wrote takes, which stands for what it is handed ([`Context::hand`]). A judgment reads the first alone.
pub fn read_for_a_reader(context: &Context, term: &Term) -> Term {
    read_through(context, term, |name| stands_for(context, name))
}

/// `term` by the names its reader has for its locals, as a report shows it: each one that is none of theirs read as the term it stands for ([`read_for_a_reader`]), one nobody named that an arm in force solved as what it was solved to, and each that stands for none written as the variable an arm solved to it. Under `e: Eq()(n, m)` the arm `refl()` holds `n` and `m` both to a variable of the constructor's, and a type there that names it is told of `n`; under `e: Eq()(n, 0)` it is told of `0`.
///
/// Of several variables that are the one local, the outermost is taken whose name still reaches ([`reached_by_name`]): one a later binder took is no way to say it. A local no variable is, as the length a list's own is one more than, is left as it is.
pub fn read_by_name(context: &Context, term: &Term) -> Term {
    let term = read_through(context, term, |name| {
        stands_for(context, name).or_else(|| match is_unnamed(context, name) {
            true => context.refinement_of(name),
            false => None,
        })
    });
    let mut unnamed = locals_outside_spines(&term);
    unnamed.retain(|local| !local.nameable());
    if unnamed.is_empty() {
        return term;
    }

    let reached = reached_by_name(context, context.local_binders());
    let mut names = Vec::new();
    for (name, _) in context.local_binders() {
        if !reached.contains(name) {
            continue;
        }
        let name = Term::free_var(name);
        if let Subterm::Var(var) = &*matched_on(context, &name)
            && let Some(local) = var.as_free()
            && unnamed.remove(local)
        {
            names.push((*local, name));
        }
    }

    read_outside_spines(&term, &names)
}

/// Whether `name` is a local nobody named: no name a program writes, and no member of a recursion.
fn is_unnamed(context: &Context, name: &Free) -> bool {
    !name.nameable() && !context.is_recursive_member(name)
}

/// The term a `let` says of `name`, a local nobody named.
fn unnamed_as<'c>(context: &'c Context, name: &Free) -> Option<&'c Term> {
    match is_unnamed(context, name) {
        true => context.definition_body(name),
        false => None,
    }
}

/// What `name` stands for to a report's reader ([`read_for_a_reader`]).
fn stands_for<'c>(context: &'c Context, name: &Free) -> Option<&'c Term> {
    context.handed(name).or_else(|| unnamed_as(context, name))
}

/// `term` with the solutions that have landed substituted, and each local `stands` answers for read as its answer, until it names none.
fn read_through<'c>(
    context: &'c Context,
    term: &Term,
    stands: impl Fn(&Free) -> Option<&'c Term>,
) -> Term {
    let begun = |name: Option<Free>, term: &Term| {
        let term = zonk_solved_term_metas(context, term);
        let unnamed = locals_outside_spines(&term)
            .into_iter()
            .filter_map(|name| Some((name, stands(&name)?.clone())))
            .collect::<Vec<_>>();

        (name, term, unnamed)
    };
    let mut values = HashMap::<Free, Term>::new();
    let mut open = Vec::new();
    let mut reading = begun(None, term);
    loop {
        let (name, term, unnamed) = &reading;
        if let Some((inner, value)) = unnamed.iter().find(|(name, _)| !values.contains_key(name)) {
            let inner = begun(Some(*inner), value);
            open.push(mem::replace(&mut reading, inner));
            continue;
        }

        let known = unnamed
            .iter()
            .map(|(name, _)| (*name, values[name].clone()))
            .collect::<Vec<_>>();
        // Both are read through their solutions already, and what a spine keeps is not read.
        let read = read_outside_spines(term, &known);
        let Some(name) = *name else {
            return read;
        };
        values.insert(name, read);
        reading = open
            .pop()
            .expect("a name's value is read for the term that names it");
    }
}

/// `term` as a report shows it to its reader: as it is held ([`held`]), with every redex that unfolds no name contracted ([`contracted_redexes`]) and each text or character the compiler built written as the literal its value is ([`spelled_texts`]), where the reader writes that ([`reader_writes`]); and evaluated where they do not ([`evaluated`]). A type nobody wrote reads as its reader can write it, a format's built a character at a time, through its texts.
///
/// What is held is what a written type stands for, under the name it was written with: an alias as its call, a dictionary by the name a `let` gives it, a region by its constant.
pub fn resolved_for_display(reporting: &mut Reporting, term: &Term) -> Term {
    let contracted = held_contracted(reporting, term);
    let shown = spelled_texts(reporting, &contracted);
    match reader_writes(reporting, &shown) {
        true => shown,
        false => evaluated(reporting, term),
    }
}

/// `term` as it is held ([`held`]), with every redex that unfolds no name contracted ([`contracted_redexes`]). A contraction reduction refuses shows the term as it is held, as an evaluation it refuses does.
fn held_contracted(reporting: &mut Reporting, term: &Term) -> Term {
    let held = held(reporting, term);
    match contracted_redexes(reporting, &held) {
        Ok(contracted) => contracted,
        Err(_refused) => held,
    }
}

/// [`held_contracted`], a redex it leaves standing at the head of `term` contracted as well ([`contracted_at_head`]). What a side of a comparison is, a call, a value or another former, and which definition it calls, are what its head comes to.
fn held_at_head(reporting: &mut Reporting, term: &Term) -> Term {
    let held = held(reporting, term);
    match contracted_at_head(reporting, &held) {
        Ok(contracted) => contracted,
        Err(_refused) => held,
    }
}

/// `term` deep-[`normalize`]d, for a report whose reader cannot write it as it is held ([`resolved_for_display`]), so a stuck concept-method projection standing in an index position collapses to the value it denotes (`Vec(Nat, (sys/witness~0).0(0, 1))` → `Vec(Nat, 1)`) rather than surfacing compiler-internal witness machinery. A normalization that exhausts its budget shows the term as it is held.
///
/// A call stands as it is held where what it comes to is not its reader's to write and the term it is kept in then is ([`evaluated_for_reader`]).
///
/// Normalization is the whole story only while the operand type is concrete. Under a `use Add(A)` parameter the projection is stuck on an abstract witness and no amount of reduction reaches the operator; the report writes it as the operator where its refusal is settled ([`written`](fn@crate::written)), resolution answering there with that binder.
fn evaluated(reporting: &mut Reporting, term: &Term) -> Term {
    let held = held(reporting, term);

    match evaluated_for_reader(reporting, held.clone()) {
        Ok((shown, _whole)) => shown,
        Err(_refused) => held,
    }
}

/// `term` evaluated as its reader can write it, beside what it comes to whole where that is not theirs to write: each call whose value they do not write stands as it is held ([`normalize_for`]), so two that part in such values alone are told apart by the whole. A call stands so only where that leaves the reader a term they write. One holding more that is not theirs is no program either way, and is shown by its values throughout, which say more than a call among them does. The reader is asked of each call only where the whole is not theirs, since each question writes the term it is asked of ([`reader_writes`]).
pub fn evaluated_for_reader(
    context: &mut Context,
    term: Term,
) -> Result<(Term, Option<Term>), ReduceError> {
    let whole = normalize(context, term.clone())?;
    if reader_writes(context, &whole) {
        return Ok((whole, None));
    }

    Ok(match normalize_for(context, term, reader_writes) {
        Ok(shown) if reader_writes(context, &shown) => (shown, Some(whole)),
        // Refused, the second reading leaves the whole, as one that makes no program of it does.
        Ok(_) | Err(_) => (whole, None),
    })
}

/// `term` with each text and character that is no literal written as the literal its value is, where it evaluates to one: the language spells a text one way, and how the compiler built one — a format's parse, a character at a time — is no part of what its reader wrote.
fn spelled_texts(reporting: &mut Reporting, term: &Term) -> Term {
    let texts = literal_carriers(reporting);
    let mut built = Vec::new();
    term.walk(
        &mut HashSet::new(),
        |seen, node| {
            if !seen.insert(node.identity()) {
                return Enter::Skip(());
            }
            match &**node {
                Subterm::Struct(text)
                    if texts.contains(&text.name)
                        && !is_spelled(text)
                        && node.closed()
                        && !node.has_metavar() =>
                {
                    built.push(node.clone());
                    Enter::Skip(())
                }
                _ => Enter::Descend,
            }
        },
        |_, _, _| (),
    );
    let mut values = HashMap::new();
    for text in built {
        // A text whose evaluation exhausts the budget stays as it is held.
        if let Ok(value) = normalize(reporting, text.clone())
            && let Subterm::Struct(literal) = &*value
            && is_spelled(literal)
        {
            values.insert(text.identity(), value);
        }
    }
    if values.is_empty() {
        return term.clone();
    }
    let mut visit = Visit::rewriting_shared(Box::new(move |_, node: &Term| {
        values.get(&node.identity()).cloned()
    }));

    term.traverse(&mut visit)
}

/// Whether a text or a character is a literal a printer writes as `"…"` or `'…'`: its first field, a text's bytes or a character's code, is a literal itself.
fn is_spelled(literal: &Struct) -> bool {
    matches!(
        literal.fields.first().map(|field| &**field),
        Some(Subterm::Intrinsic(Intrinsic::Bytes(_) | Intrinsic::Nat(_)))
    )
}

/// Whether a program of the reader's writes `term` where they stand ([`written`](fn@crate::written)): every declaration it names, a member of a recursion by its local among them ([`Context::member_named`]), and every row it calls by its declaration, is one they reach ([`Context::reader_writes`]), so is every operation of `/sys` it holds ([`writes_operation`]), and it holds no literal, field read or constructor taken apart of a representation closed where they stand ([`opens`]).
pub fn reader_writes(context: &mut Context, term: &Term) -> bool {
    let written = written(context, term);
    let mentioned = Bound::<Lowered>::mentions(&written);
    let members = mentioned
        .locals()
        .filter_map(|local| context.member_named(local));
    if !mentioned
        .declarations()
        .chain(members)
        .all(|name| context.reader_writes(name))
    {
        return false;
    }
    let mut writes = true;
    written.each_occurrence(&mut HashSet::new(), &mut |node| {
        let Node::Core(node) = &**node else {
            return;
        };
        writes &= match node {
            Subterm::Intrinsic(operation) => writes_operation(context, operation),
            // A literal, a field read and a constructor taken apart are a representation's, so a reader writes them where it is open to them.
            Subterm::Struct(Struct { name, .. })
            | Subterm::Proj(Proj {
                field: Field::Struct(name, _),
                ..
            })
            | Subterm::Variant(Variant { name, .. })
            | Subterm::Match(Match {
                cases: Cases::Induct { family: name, .. },
                ..
            }) => opens(context, name),
            // A form of the grammar's own, whose names are read above.
            Subterm::Sort(_)
            | Subterm::FuncType(_)
            | Subterm::Func(_)
            | Subterm::Apply(_)
            | Subterm::TupleType(_)
            | Subterm::Tuple(_)
            | Subterm::InductType(_)
            | Subterm::StructType(_)
            | Subterm::Proj(_)
            | Subterm::Match(_)
            | Subterm::Let(_)
            | Subterm::Instance(_)
            | Subterm::Var(_)
            | Subterm::Metavar(_) => true,
        };
    });

    writes
}

/// `term` with each metavariable parked numerals wait on shown as the default they would take together. A report can be made before their term completes — a turnaround that fails while a numeral still waits — and would show `Option(?)` for `Option/some(1)`, whose type every reader knows. A side that is such a metavariable itself is left as it stands: the report is then about what that metavariable may be, which the default does not answer.
fn numerals_at_their_default(context: &Context, term: &Term) -> Term {
    if !term.has_metavar() || matches!(&**term, Subterm::Metavar(_)) {
        return term.clone();
    }
    let waiting = context.waiting_numerals();
    if waiting.is_empty() {
        return term.clone();
    }

    let zonked = zonk_solved_term_metas(context, term);
    let defaults = waiting
        .iter()
        .filter_map(|(id, literals)| {
            // A default that is not in hand is not shown: the metavariable stays the `?` it is.
            let default = numeral_default(context, literals).ok()?;

            Some((*id, default))
        })
        .collect::<BTreeMap<_, _>>();
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| match &**term {
        Subterm::Metavar(metavar) => defaults.get(&metavar.id).cloned(),
        _ => None,
    }));

    zonked.traverse(&mut visit)
}

/// A `type_mismatch` error naming both sides in their best-effort display form (see [`resolved_for_display`]) — unless `term`, the node the conversion was about, is the `/std/ops/Monad/bind` application a postfix `!` desugars to and the region it hoisted to has nothing to sequence in, or the sides are the sorts a specialized report names. `module` is where it was raised, which [`unembedded_action`] reads, and `sides` are the two held unsettled, which [`sort_decided_twice`] reads.
///
/// `bind` produces `M(B)`, so the generic report names a type the author never wrote, mentions neither the `!` nor the region that rejected it, and leaks the still-unsolved `B`. The specialized report names the monad the region would have to be and the type it actually has.
fn display_mismatch(
    reporting: &mut Reporting,
    term: Option<&Lowered>,
    module: Option<&Qualifier>,
    [this_side, that_side]: &[Term; 2],
    this: &Term,
    that: &Term,
) -> Error {
    if let Some(report) = sort_decided_twice(reporting, this_side, that_side) {
        return report;
    }

    let this = resolved_for_display(reporting, this);
    let that = resolved_for_display(reporting, that);

    // Read on each side's weak head, since a side is shown as it is held: `Names()` wraps no result where it stands for `Nat`. A side whose weak head the budget refuses is no side this report can be told of, and neither is one still open: a region nothing has given a type is not one that sequences nothing, and what refused the pair is said beside it ([`said_beside`]).
    let wraps = |reporting: &mut Reporting, side: &Term| {
        let head = reduce_forced(reporting, side.clone()).ok()?;

        (!matches!(&*head, Subterm::Metavar(_))).then(|| wraps_a_result(&head))
    };
    if term.is_some_and(|term| is_sequencing(reporting, term))
        && wraps(reporting, &this) == Some(true)
        && wraps(reporting, &that) == Some(false)
    {
        return Error::stranded_sequencing(required_region_type(reporting, &this), that);
    }
    if let Some(term) = term
        && let Some(report) = unembedded_action(reporting, term, module, &this, &that)
    {
        return report;
    }
    if let Some(report) = implicit_at_other_sort(reporting, &this, &that) {
        return report;
    }

    Error::type_mismatch(this, that)
}

/// `report` naming the value a type it states rests on ([`Error::Resting`]), where one does ([`rests_on`]): the type a witness is wanted at, the type read for a shape it did not have, and a side of a mismatch whose other side has a former. Two sides that both rest are apart by more than what either rests on, and a mismatch told of what was given says its way on already.
///
/// It is read where the report is built, standing on the frames the refusal was raised on, since what a value is known to be there is what decides whether anything rests on it.
fn resting(reporting: &mut Reporting, report: Error) -> Error {
    let rests = match &report {
        Error::NoWitness { goal, .. } => reduce_forced(reporting, goal.held().clone())
            .ok()
            .and_then(|goal| match &*goal {
                Subterm::StructType(concept) => concept
                    .params
                    .iter()
                    .find_map(|type_| Some((type_.clone(), rests_on(reporting, type_)?))),
                _ => None,
            }),
        Error::TypeMismatch { given: Some(_), .. } => None,
        Error::TypeMismatch {
            inferred, expected, ..
        } => {
            let [inferred, expected] = [inferred.held(), expected.held()];

            [(inferred, expected), (expected, inferred)]
                .into_iter()
                .find_map(|(type_, other)| {
                    let value = rests_on(reporting, type_)?;
                    let other = reduce_forced(reporting, other.clone()).ok()?;
                    let formed = matches!(&*other, Subterm::FuncType(_))
                        || HeadKey::of_whnf(&other).is_some();

                    formed.then(|| (type_.clone(), value))
                })
        }
        report => report
            .stated_types()
            .into_iter()
            .next()
            .and_then(|type_| Some((type_.clone(), rests_on(reporting, type_)?))),
    };

    match rests {
        Some((type_, value)) => Error::Resting {
            type_: Box::new(type_.into()),
            value: Box::new(value.into()),
            error: Box::new(report),
        },
        None => report,
    }
}

/// The value that says which type `type_` is, as its reader writes it: what the `match` its unfolding stops at takes apart ([`unfolded_with`]), a variable, a field read or a call alike, since an arm on any of the three is known to be of its case. Where that is a `match` of its own, as a mode chosen by a flag is, it is what the innermost takes apart, whose arm says what the others come to.
///
/// `None` for a type that has a former; for one headed by a variable, which no case says anything of, or by a call of a recursion, of which a case settles one step; for one written as the `match` itself, which shows what it takes apart; for a proposition, whose proof need not go by cases; where the value waits on what nothing inferred, or is not its reader's to write; and where no arm of theirs says which type it is: one of a type with no case, or whose cases are private where they stand, and one on a value that names neither a local nor a loop, of which an arm records nothing ([`Context::records_of`]).
fn rests_on(reporting: &mut Reporting, type_: &Term) -> Option<Term> {
    if matches!(&**type_, Subterm::Match(_)) {
        return None;
    }
    let reduced = reduce_forced(reporting, type_.clone()).ok()?;
    let unfolded = unfolded_with(reporting, &reduced).ok()?;
    let Subterm::Match(outermost) = &*unfolded else {
        return None;
    };
    let mut stopped = outermost;
    while let Subterm::Match(within) = &*stopped.head {
        stopped = within;
    }
    let Match { head, cases, .. } = stopped;
    if stuck_on_metavar(reporting, head) || !matches!(is_prop(reporting, type_), Ok(false)) {
        return None;
    }
    if let Cases::Induct { family, cases, .. } = cases
        && (cases.is_empty() || !opens(reporting, family))
    {
        return None;
    }
    if !reporting.records_of(&reporting.certifier_spelling(head)) {
        return None;
    }

    // A text or a character is matched by its literal, where its match takes apart the bytes or the code it holds.
    let head = match &**head {
        Subterm::Proj(Proj {
            head: whole,
            field: Field::Struct(name, _),
        }) if literal_carriers(reporting).contains(name) => whole,
        _ => head,
    };
    let value = resolved_for_display(reporting, head);
    let named = locals_outside_spines(&value).iter().all(Free::nameable);
    let written = !matches!(&*value, Subterm::Match(_) | Subterm::Let(_))
        && named
        && reader_writes(reporting, &value);

    written.then_some(value)
}

/// `report`, a mismatch's, with what conversion said beside the mismatch. The plain report of two sides gives way to a rejected candidate's, its two sides not having been found apart. Any other report says what it says already: one that names the cause, an implicit handed a term of another sort among them, is not replaced by the check that refused the same thing.
fn said_beside(reporting: &mut Reporting, report: Error, beside: Option<Beside>) -> Error {
    match (report, beside) {
        (Error::TypeMismatch { .. }, Some(Beside::Rejected(rejected))) => {
            rejected_candidate(reporting, *rejected)
        }
        (Error::TypeMismatch { .. }, Some(Beside::Escaping(escaping))) => {
            escaping_binder(reporting, *escaping)
        }
        (report, _) => report,
    }
}

/// The report of a candidate conversion found for a metavariable and saw refused where the metavariable was born ([`Rejected`]): the metavariable by what it is, the candidate as a report shows a term, and the check's refusal, standing where the metavariable was born, which is where the candidate is written for its reader. It stands in place of the mismatch of the pair conversion was comparing, which was not found apart.
fn rejected_candidate(reporting: &mut Reporting, rejected: Rejected) -> Error {
    let Rejected {
        metavar,
        candidate,
        error,
    } = rejected;
    // The check ran where the metavariable was born, so its refusal stands there already, unless nothing scoped it.
    let born = reporting
        .metavar_entry(metavar.id)
        .map(|entry| entry.frames().clone());
    let scope = match born {
        Some(born) => reporting.at_birth(&born, |context| context.reader_scope()),
        None => reporting.reader_scope(),
    };

    Error::rejected_candidate(
        watched(reporting, metavar.id, Some(&metavar.origin)),
        resolved_for_display(reporting, &candidate),
        error.in_scope(scope),
    )
}

/// The report of a candidate conversion found for a metavariable that names a binder out of the metavariable's scope ([`Escaping`]): the metavariable by what it is, the candidate and the binder as a report shows a term, and where the binder is written, which the report notes as a second place.
fn escaping_binder(reporting: &mut Reporting, escaping: Escaping) -> Error {
    let Escaping {
        metavar,
        candidate,
        binder,
    } = escaping;
    let bound = match &binder {
        Mention::Local(local) => reporting
            .written_of(local)
            .and_then(|written| reporting.refused_binder(written.ordinal)),
        Mention::Declaration(_) => None,
    };
    let named = match &binder {
        Mention::Local(local) => Term::free_var(local),
        Mention::Declaration(declaration) => Term::instance(*declaration, Universes::default()),
    };

    Error::binder_out_of_scope(
        watched(reporting, metavar.id, Some(&metavar.origin)),
        resolved_for_display(reporting, &candidate),
        resolved_for_display(reporting, &named),
        bound,
    )
}

/// The specialized report for two sorts apart where one is a `Sort` the declaration wrote and an earlier term decided: the reader wrote neither sort, and what refuses this term is the other's decision. Read off the sides as conversion held them: the display form settles each quality to the sort it was solved to, and a written `Sort` is told from that sort nowhere after.
fn sort_decided_twice(context: &mut Context, this: &Term, that: &Term) -> Option<Error> {
    let inferred = reduce_forced(context, this.clone()).ok()?;
    let expected = reduce_forced(context, that.clone()).ok()?;
    let (
        Subterm::Sort(Sort {
            quality: inferred,
            level: _,
        }),
        Subterm::Sort(Sort {
            quality: expected,
            level: _,
        }),
    ) = (&*inferred, &*expected)
    else {
        return None;
    };
    let universes = context.universes();

    // The side that is the written `Sort` states what the earlier term decided, and the other what this one needs of it.
    [(*inferred, *expected), (*expected, *inferred)]
        .into_iter()
        .find_map(|(needed, written)| {
            let other = universes.written_decision(written)?;
            match universes.quality(needed) {
                needed @ (Quality::Prop | Quality::Type)
                    if needed != universes.quality(written) =>
                {
                    Some(Error::sort_decided_twice(needed.is_prop(), other))
                }
                _ => None,
            }
        })
}

/// The specialized report for an argument handed where an implicit argument declared at the other sort is still open: `this` is the one candidate the argument offers the implicit `that` stands for, a proposition where the implicit is declared at `Type` and a type where it is declared at `Prop`, and neither sort admits what stands at the other, so the implicit stays unsolved and the generic report names it `?`.
///
/// Where `this` stands at a `Sort` the declaration wrote, an earlier term decided the sort it is at, and the report is that the two terms decide it apart.
fn implicit_at_other_sort(context: &mut Context, this: &Term, that: &Term) -> Option<Error> {
    let Subterm::Metavar(Metavar {
        id,
        origin: MetavarOrigin::Implicit(site),
        ..
    }) = &**that
    else {
        return None;
    };
    if context.metavar_solution(*id).is_some() {
        return None;
    }
    let declared = context.metavar_entry(*id)?.result().clone();
    let declared = reduce_forced(context, declared).ok()?;
    let Subterm::Sort(Sort {
        quality: declared,
        level: _,
    }) = &*declared
    else {
        return None;
    };
    let declared = context.universes().quality(*declared);

    // A type still stuck on a metavariable is read as a type's where nothing states its sort, which says nothing of what it comes to.
    let given = reduce_forced(context, this.clone()).ok()?;
    if stuck_on_metavar(context, &given) {
        return None;
    }
    let proposition = match (quality_of(context, this).ok()??, declared) {
        (Quality::Prop, Quality::Type) => true,
        (Quality::Type, Quality::Prop) => false,
        _ => return None,
    };
    if let Some(other) = decided_sort_of(context, this) {
        return Some(Error::sort_decided_twice(!proposition, other));
    }

    Some(Error::implicit_at_other_sort(
        slot_of(context, site),
        this.clone(),
        proposition,
    ))
}

/// The specialized report for a mismatch between the actions of two monads, which conversion tells apart as a `!` asks it ([`monads_differ`]): an action of one monad where another is expected. A `!` embeds the action it runs through the declared `Lift` witness, its monad read off the action's type, and nothing else embeds one, so this is an action no `!` runs, and `Monad/lift(action)` written out is the remedy the report names, where an edge may carry it there from `module` ([`may_embed`]). Where none may, the report names what takes the action to the monad expected ([`passages`]). `None` for every other mismatch, which keeps the generic report — two actions nothing takes from the one monad to the other, and two of one family, are told as the types they are — and for one whose monads cannot be read or compared, exhaustion included, since the refusal this decorates is already the verdict.
fn unembedded_action(
    context: &mut Reporting,
    term: &Lowered,
    module: Option<&Qualifier>,
    this: &Term,
    that: &Term,
) -> Option<Error> {
    let this_whnf = reduce_forced(context, this.clone()).ok()?;
    let that_whnf = reduce_forced(context, that.clone()).ok()?;
    if !is_action(context, &this_whnf).ok()? || !is_action(context, &that_whnf).ok()? {
        return None;
    }
    let action = monad_of(context, &this_whnf, &Term::type_ground()).ok()??;
    let expected = monad_of(context, &that_whnf, &Term::type_ground()).ok()??;

    if !monads_differ(context, &action, &expected).ok()? {
        return None;
    }
    let formers = [&this_whnf, &that_whnf].map(HeadKey::of_whnf);
    let formers = formers.each_ref().map(Option::as_ref);
    let mut taken = Vec::new();
    if !may_embed(context, module, formers).ok()? {
        if formers[0] != formers[1] {
            taken = passages(context, Some(this), [&action, &expected], formers, None);
        }
        if taken.is_empty() {
            return None;
        }
    }

    let premise = embedding_premise(context, term, [&action, &expected]);

    Some(Error::unembedded_action(
        this.clone(),
        that.clone(),
        premise,
        taken,
    ))
}

/// The premise that embeds an action of the monad `action` in `expected`, as its reader writes it: where `term` is an action a `!` runs, which the lift around it noted ([`EmbeddingSite`](crate::EmbeddingSite)), and its monad is a variable, whose last argument is read as the value ([`monad_of`]). The region's monad is named as the program wrote it ([`written_monad`]). Nothing of the reading is left behind.
fn embedding_premise(
    context: &mut Reporting,
    term: &Lowered,
    [action, expected]: [&Term; 2],
) -> Option<Term> {
    let region = context.embedding_site(&term.extent()?)?.region.clone();
    if !matches!(
        MonadHead::of(context, action),
        Ok(Some(MonadHead::Variable(_)))
    ) {
        return None;
    }
    let written = written_monad(context, &region, expected);
    let lift = Global::Authored(context.syntax().lift.lift.concept.authored());
    let monads = [action, written.as_ref().unwrap_or(expected)];
    let edge = Lowered::apply(Lowered::written(lift), monads.map(embed));

    context
        .asking(|context| {
            let (edge, _) = elaborate(context, &edge, Mode::Infer)?;

            Ok(goal_shown(context, &edge))
        })
        .ok()
}

/// The report for a comparison about `term` that nothing decided, `expected` its open side and `frames` those it waited on, where `term` is an action a `!` runs and nothing named its monad: its type and its region's as the program wrote them, with the premise that says both ([`embedding_premise`]). An item takes the region's own monad for one nothing named where that monad embeds in itself, as `Io` does, and the two are then a mismatch ([`unembedded_action`]). Where it does not, as `Parse` does not, the comparison waits to the end, and the way out is the same.
pub fn unnamed_monad(
    reporting: &mut Reporting,
    term: &Lowered,
    expected: &Term,
    frames: &HeldFrames,
) -> Option<Error> {
    let Subterm::Apply(Apply { head, .. }) = &**expected else {
        return None;
    };
    if !matches!(&**head, Subterm::Metavar(_)) {
        return None;
    }
    let site = reporting.embedding_site(&term.extent()?)?.clone();

    reporting.standing_on(frames, |context| {
        let mut reporting = Reporting(context);
        let action = reduce_forced(&mut reporting, site.action.clone()).ok()?;
        let region = reduce_forced(&mut reporting, site.region.clone()).ok()?;
        let action = monad_of(&mut reporting, &action, &Term::type_ground()).ok()??;
        let region = monad_of(&mut reporting, &region, &Term::type_ground()).ok()??;
        let premise = embedding_premise(&mut reporting, term, [&action, &region])?;

        Some(Error::unembedded_action(
            resolved_for_display(&mut reporting, &site.action),
            resolved_for_display(&mut reporting, &site.region),
            Some(premise),
            Vec::new(),
        ))
    })
}

/// Whether `term` is a call of `/std/ops/Monad`'s `bind` — what every `!` is elaborated as, and the only shape whose result type is an `M(B)` a stranded sequencing can clash on.
fn is_sequencing(context: &Context, term: &Lowered) -> bool {
    let Node::Core(Subterm::Apply(Apply { head, .. })) = &**term else {
        return false;
    };
    let bind = context.syntax().monad.bind;

    matches!(
        &**head,
        Node::Transient(Transient::Method(Method { concept, field }))
            if *concept == Global::Authored(bind.concept.authored()) && field == bind.field
    )
}

/// Whether `type_` stands over a result: a former applied to at least one argument, which is the shape `M(B)` always has.
///
/// Read on the expected side, this is what separates a stranded `!` from an ordinary mismatch inside a real region — `Io(Str)` against `Io(Nat)` disagrees about the result, while `Io(?)` against `Nat` is a region that cannot sequence at all. `Io` is named among the intrinsics because it is the one monad whose former is an intrinsic node rather than an application or a parameterized nominal type.
fn wraps_a_result(type_: &Term) -> bool {
    match &**type_ {
        Subterm::Apply(_) | Subterm::Intrinsic(Intrinsic::IoType(_)) => true,
        Subterm::InductType(induct) => !induct.params.is_empty(),
        Subterm::StructType(struct_) => !struct_.params.is_empty(),
        _ => false,
    }
}

/// What a stranded-sequencing report names as the region's required type: the sequenced `M(B)` with every metavariable it still carries blanked to one goal nothing solves, rendered `?`. The report wants `M(B)` for its `M` alone — `B` is what the continuation would have produced, and a region that cannot sequence never determines it.
///
/// `None` when `M` is itself one of those holes: nothing pinned the monad, so the whole spelling would be placeholders and the report says "a monad" instead.
fn required_region_type(context: &mut Context, sequenced: &Term) -> Option<Term> {
    if let Subterm::Apply(Apply { head, .. }) = &**sequenced
        && matches!(&**head, Subterm::Metavar(_))
    {
        return None;
    }

    let hole = Term::hole(context.mint_metavar());
    // Memoized on node identity: every metavariable blanks to the one hole, so a node's answer is the node's alone.
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| {
        matches!(&**term, Subterm::Metavar(_)).then(|| hole.clone())
    }));

    Some(sequenced.traverse(&mut visit))
}
