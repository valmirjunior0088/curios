mod align;
pub use align::align;
use align::*;

mod apply;
use apply::*;
pub use apply::{
    SlotPositions, attempt_discharge, called_at, insert_witness_argument, retry_discharge,
};

mod aggregate;
use aggregate::*;
pub use aggregate::{TupleLiteral, tuple_literal};

mod struct_;
pub use struct_::plain_labels;
use struct_::*;

mod binding;
use binding::*;
pub use binding::{bang_runs, is_action, literal_may_be, monads_differ, numeral_default};

mod metavar;
pub use metavar::waits_as_reference;
use metavar::*;

mod intrinsic;
use intrinsic::*;

mod match_;
use match_::*;
pub use match_::{
    Equated, beneath_equation, called_parts, decided_at, keeps_the_type_of, open_payload,
    other_ways, solutions_of, stand_beneath_steps, stating,
};

mod matrix;
use matrix::*;
pub use matrix::{Refuted, refuted_arm, waits_for_its_goal};

mod module;
pub use module::*;

#[cfg(test)]
mod test_support;

#[cfg(test)]
mod tests;

use {
    super::{
        Context, Error, Occurrence, check, elaborate_derive, expect_as, expect_elaborated, pending,
        reduce_with, resolved_for_display,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        ArgumentSite, Bound, Build, Entry, Extent, Func, FuncType, Global, Sort, Subterm, Term,
        Tuple, Universes, former_spelling, instantiate_universes, method_spelling,
    },
    curios_surface::{
        Ascribed, ConceptMethod, Lowered, Method, Node, Transient, WrittenTuple, intrinsic_former,
    },
};

/// The elaboration mode. `Infer` synthesizes a type; `Check(expected)` drives the term against a known type, hitting `expect` at each synthesizable node's turnaround and consuming `expected` directly at naturally-checked nodes (`Func`, `Tuple`, `Metavar`).
#[derive(Debug, Clone)]
pub enum Mode {
    Infer,
    Check(Expectation),
}

impl Mode {
    /// The expected type this mode carries — the second component of the key an oracle's table files by (`None` in `Infer`). The slot is no part of the key: it decides what a refusal says and whether a function waits, and neither a refusal nor the answer of a run that left something waiting is remembered.
    fn expected(&self) -> Option<Term> {
        match self {
            Mode::Check(expected) => Some(expected.type_.clone()),
            Mode::Infer => None,
        }
    }

    /// `type_`, a type this mode's expectation specializes, with the slot that expectation is the type of: what a `match`'s arm is checked at, its goal at the arm's case. A synthesizing mode names no slot, and the goal is what the arms settle among themselves.
    pub fn at(&self, type_: Term) -> Expectation {
        match self {
            Mode::Check(expected) => expected.at(type_),
            Mode::Infer => Expectation {
                among_arms: true,
                ..Expectation::own(type_)
            },
        }
    }
}

/// The type a term is checked against, and the slot of a callee it is the type of where the term fills one: what every refusal raised against it names. It travels as one value wherever the expectation flows on — a `let`'s tail, a `match`'s arms at the goal each case specializes, a parked check — and a frame that checks against a type of its own making, a lambda's body against its codomain or a binding against its annotation, states none.
#[derive(Debug, Clone)]
pub struct Expectation {
    pub type_: Term,
    pub site: Option<ArgumentSite>,
    /// Whether a function checked at it is read now, whoever hands it over having asked whether it waits ([`waits_for`](crate::waits_for)) or its turn having come. One reached any other way, as an outer function's body or an arm is, asks for itself.
    pub now: bool,
    /// Whether nothing states the type but the arms of a `match` among themselves, the first read giving it: what a refusal says, since its reader wrote it nowhere.
    pub among_arms: bool,
    /// Whether the term's author wrote the type beside it, as they do a definition's and a `let`'s annotation: a function checked at it answers what they wrote, which a refusal may ask them to write otherwise. One handed to a callee or held by a structure answers what that one takes.
    pub stated: bool,
    /// Whether what is held to the type is the one written of a parameter, and no term: a refusal then tells of no value, since none is given in the place of another.
    pub annotation: bool,
}

impl Expectation {
    /// A type a frame checks against of its own making, the slot of no callee.
    pub fn own(type_: Term) -> Self {
        Self {
            type_,
            site: None,
            now: false,
            among_arms: false,
            stated: false,
            annotation: false,
        }
    }

    /// [`Expectation::own`] of a type the term's author wrote beside it.
    pub fn stated(type_: Term) -> Self {
        Self {
            stated: true,
            ..Self::own(type_)
        }
    }

    /// [`Expectation::own`] of the type a parameter is to have, which the one written of it is held to.
    pub fn annotation(type_: Term) -> Self {
        Self {
            annotation: true,
            ..Self::own(type_)
        }
    }

    /// The type of the slot `site` a written term fills.
    pub fn of(type_: Term, site: ArgumentSite) -> Self {
        Self {
            type_,
            site: Some(site),
            now: false,
            among_arms: false,
            stated: false,
            annotation: false,
        }
    }

    /// This expectation re-aimed at `type_`, the same slot's type as a frame specializes it: a `match`'s goal at one of its cases.
    pub fn at(&self, type_: Term) -> Self {
        Self {
            type_,
            site: self.site.clone(),
            now: false,
            among_arms: self.among_arms,
            stated: self.stated,
            annotation: self.annotation,
        }
    }

    /// This expectation with `term` read at it now, where it is a function: what another form hands the expectation on to, a block's tail or an arm, asks for itself.
    pub fn read_now(self, term: &Lowered) -> Self {
        Self {
            now: matches!(&**term, Node::Core(Subterm::Func(_))),
            ..self
        }
    }
}

pub fn elaborate(context: &mut Context, term: &Lowered, mode: Mode) -> Result<(Term, Term), Error> {
    // Guarded by [`recurse`]: a child position is elaborated by descending into it, so the cycle `elaborate → elaborate_apply → check → elaborate` costs native frames per link of a right-nested argument spine. Nothing in the corpus produces a deep one — a string literal's proof is constant-size — but depth is a function of the input rather than of anything anyone wrote, and this is what makes that affordable rather than fatal.
    recurse(|| {
        // The judgment whether the term has the type it is checked at, or what type it has: written where the hearing is in force, a cached answer included, since the question was asked.
        let expected = mode.expected();
        let typing = context.open_typing(term, expected.as_ref());
        let elaborated = elaborated(context, term, mode, expected);
        if let Some(typing) = typing {
            context.close_typing(typing, &elaborated);
        }

        elaborated
    })
}

/// [`elaborate`], judged.
fn elaborated(
    context: &mut Context,
    term: &Lowered,
    mode: Mode,
    expected: Option<Term>,
) -> Result<(Term, Term), Error> {
    // Asked of the oracle's table first, where one is in progress. Placing stays outside it: an extent is an occurrence's and no part of its term, so equal terms share one unplaced entry and each is placed.
    let result = context.get_or_init_elaborated(term, expected.as_ref(), |context| {
        elaborate_subterm(context, term, mode)
    });

    // `Error::at` is first-wins, so stamping as the recursion unwinds reports the deepest node that failed.
    let (rebuilt, type_) =
        result.map_err(|error| error.at_opt(term.extent()).in_scope(context.reader_scope()))?;

    let rebuilt = match term.extent() {
        Some(extent) => rebuilt.with_extent(extent),
        None => rebuilt,
    };

    // Every settled node passes here with the type it settled at, which a walk over the finished term could only re-derive: what a declaration's record says each place its text wrote settled at is read off it. Taken after the restamp so the recorded term is the one that reaches the module, outside the oracle's table so a hit records too, and independent of `Mode` because `type_` is the term's type whether it was checked or inferred.
    if !nobody_wrote(term) {
        context.record_checked(&rebuilt, &type_);
    }

    Ok((rebuilt, type_))
}

/// Whether `term` is one a compile writes where the text writes another: the region a `!` opens, read as a call of `bind`, or the call of a method the compiler names ([`Lowered::registered_method`]), whose head stands nowhere, where a name a text writes stands at its own place.
///
/// Its place is lent to it, for a refusal to point at, and answers what is written there: the value a `!` gives, the action a `lift` is put around, the tail a program's `execute` is.
fn nobody_wrote(term: &Lowered) -> bool {
    match &**term {
        Node::Transient(Transient::Bang(_)) => true,
        Node::Core(Subterm::Apply(call)) => {
            matches!(&*call.head, Node::Transient(Transient::Method(_)))
                && call.head.extent().is_none()
        }
        _ => false,
    }
}

/// Elaborate `term` as a type/proposition without inventing an arbitrary expected universe upper bound.
pub fn check_is_sort(context: &mut Context, term: &Lowered) -> Result<(Term, Sort), Error> {
    let (rebuilt, inferred) = match &**term {
        Node::Core(Subterm::Metavar(_)) => {
            let sort = context.universes_mut().fresh_sort();
            elaborate(context, term, Mode::Check(Expectation::own(sort)))?
        }
        // `()` and a function are checked against a type, so the tuple rule refuses the one and the function rule the other, and each says how the type meant is written.
        _ if tuple_literal(term).is_some_and(|literal| literal.fields.is_empty())
            || matches!(&**term, Node::Core(Subterm::Func(_))) =>
        {
            elaborate(
                context,
                term,
                Mode::Check(Expectation::own(Term::type_ground())),
            )?
        }
        _ => elaborate(context, term, Mode::Infer)?,
    };

    match &*reduce_with(context, &inferred)? {
        Subterm::Sort(Sort { quality, level }) => Ok((
            rebuilt,
            Sort {
                quality: context.universes().quality(*quality),
                level: level.clone(),
            },
        )),
        // The type as inferred is what is reported, and not its reduct: the display form evaluates it where its reader cannot write it ([`resolved_for_display`]). Located here, at the term written where a type is wanted: the refusal is raised once its elaboration has returned, so no frame of that term is left to place it.
        _ => Err(pending(context, [&inferred], |reporting, [inferred]| {
            Error::type_mismatch(
                resolved_for_display(reporting, &inferred),
                Term::type_ground(),
            )
        })
        .at_opt(term.extent())),
    }
}

/// A term stated at a type: the type is elaborated as one, the term is checked against it, and the term is what is left — the node itself never reaches a later stage. Where a type is expected of the whole, the stated one is measured against it first, so the term is checked at a type that already carries what the position knows.
fn elaborate_ascribed(
    context: &mut Context,
    ascribed: &Ascribed,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let (type_, _) = check_is_sort(context, &ascribed.type_)?;
    if let Mode::Check(expected) = &mode {
        expect_as(context, term, &type_, expected)?;
    }
    let checked = check(context, &ascribed.term, type_.clone())?;

    Ok((checked, type_))
}

/// Synthesize a lambda no expectation reached, for the term that awaits its type and has read its parts ([`Context::complete`](super::Context)): the infer walk with each unannotated domain admitted as a metavariable named after its binder, pinned by the body or by whatever the settled type later unifies with, rather than refused, and the body read with no expectation, as its annotations leave it. Only a completion may ask for it — while the expectation could still gain structure, committing the lambda's written shape would guess. Deliberately outside the oracle's table: the metavariables it admits are this occurrence's own. The extent restamp and checked-record mirror [`elaborate`]'s tail, so the settled node reaches the module exactly as an ordinarily elaborated one does.
pub fn elaborate_func_settle(
    context: &mut Context,
    func: &Func<Lowered>,
    term: &Lowered,
) -> Result<(Term, Term), Error> {
    let (rebuilt, type_) =
        elaborate_func_infer(context, &func.telescope, &func.plicities(), Some(term))
            .map_err(|error| error.at_opt(term.extent()).in_scope(context.reader_scope()))?;
    let rebuilt = match term.extent() {
        Some(extent) => rebuilt.with_extent(extent),
        None => rebuilt,
    };
    context.record_checked(&rebuilt, &type_);
    Ok((rebuilt, type_))
}

fn elaborate_subterm(
    context: &mut Context,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    // A bare variable whose type leads with a hidden binder waits where its expectation has not decided whether that binder is inserted.
    if let Mode::Check(expected) = &mode
        && waits_as_reference(context, term, &expected.type_)?
    {
        return park_checking(context, term, expected);
    }

    // An intrinsic former written by its name and applied in full is elaborated as its node.
    if let Some(node) = written_intrinsic_former(context.syntax().roots.sys, term) {
        return elaborate(context, &node, mode);
    }

    // Synthesizable nodes compute their type and hit the `expect` turnaround in `Check` mode; naturally-checked nodes (and the mode-propagating `Let`) consume `mode` directly and return early. Every arm returns the rebuilt term — binders re-closed, lambda domains solved.
    let (rebuilt, type_) = match &**term {
        Node::Core(Subterm::Sort(sort)) => (
            Term::from(Subterm::Sort(sort.clone())),
            Term::type_at(sort.level.succ().map_err(Error::from)?),
        ),
        Node::Core(Subterm::Instance(instance)) => {
            let type_ = context
                .instantiate_declaration_at(&instance.name, &instance.universes, term.extent())?
                .ok_or_else(|| {
                    context.unbound_variable(Term::from(Subterm::Instance(instance.clone())))
                })?;
            (Term::from(Subterm::Instance(instance.clone())), type_)
        }
        Node::Transient(Transient::Name(name)) => {
            let Some((written, type_)) = reference(context, *name, term.extent())? else {
                return Err(context.unbound_name(*name));
            };
            // The occurrence's extent moves onto what replaces it.
            let rebuilt = match term.extent() {
                Some(extent) => written.with_extent(extent),
                None => written,
            };
            (rebuilt, type_)
        }
        Node::Transient(Transient::Method(method)) => {
            let Some((form, type_)) = method_form(context, method, term.extent())? else {
                return Err(missing_method(context, method));
            };
            let rebuilt = match term.extent() {
                Some(extent) => form.with_extent(extent),
                None => form,
            };
            (rebuilt, type_)
        }
        Node::Core(Subterm::Intrinsic(intrinsic)) => {
            return context.awaiting(|context| elaborate_intrinsic(context, term, intrinsic, mode));
        }
        Node::Core(Subterm::Match(m)) => return elaborate_match(context, m, term, mode),
        Node::Core(Subterm::FuncType(ft)) => elaborate_func_type(context, ft)?,
        Node::Core(Subterm::Apply(apply)) => {
            return context.awaiting(|context| elaborate_apply(context, apply, term, mode));
        }
        Node::Core(Subterm::TupleType(tt)) => elaborate_tuple_type(context, tt, term.extent())?,
        Node::Core(Subterm::Proj(proj)) => elaborate_proj(context, proj)?,
        Node::Transient(Transient::Proj(proj)) => {
            elaborate_written_proj(context, proj, term.extent())?
        }
        Node::Core(Subterm::Let(let_)) => return elaborate_let(context, let_, mode),
        // A binder, which no instance is chosen for: only a declaration is generalized.
        Node::Core(Subterm::Var(var)) => {
            let rebuilt = Term::from(Subterm::Var(var.clone()));
            match var.as_free().and_then(|free| context.assumption(free)) {
                Some(type_) => (rebuilt, type_.clone()),
                None => return Err(context.unbound_variable(rebuilt)),
            }
        }
        Node::Core(Subterm::Func(func)) => return elaborate_func(context, func, term, mode),
        Node::Core(Subterm::Tuple(Tuple { fields })) => {
            return elaborate_tuple(context, fields, &[], term, mode);
        }
        Node::Transient(Transient::Tuple(WrittenTuple { fields, names })) => {
            return elaborate_tuple(context, fields, names, term, mode);
        }
        Node::Transient(Transient::Infix(infix)) => {
            return context.awaiting(|context| elaborate_infix(context, infix, term, mode));
        }
        Node::Transient(Transient::NumLit(num_lit)) => {
            return elaborate_num_lit(context, num_lit, term, mode);
        }
        Node::Transient(Transient::Bang(bang)) => {
            return elaborate_bang(context, bang, term, mode);
        }
        Node::Transient(Transient::Derive) => return elaborate_derive(context, term, mode),
        Node::Transient(Transient::Ascribed(ascribed)) => {
            return elaborate_ascribed(context, ascribed, term, mode);
        }
        Node::Transient(Transient::Matrix(matrix)) => {
            // An arm that met an open part of the goal would solve it at its own case, so the match waits for what may give that part.
            if let Mode::Check(expected) = &mode
                && waits_for_its_goal(context, matrix, &expected.type_)?
            {
                return park_checking(context, term, expected);
            }

            return elaborate_matrix(context, matrix, term, mode);
        }
        Node::Transient(Transient::Hole(_) | Transient::Goal(_) | Transient::Sort(_)) => {
            unreachable!(
                "a hole, a goal or a sort lowering keyed is minted where its attempt opens, before elaboration reads it"
            )
        }
        Node::Core(Subterm::Metavar(metavar)) => {
            return elaborate_metavar(context, metavar, term, mode);
        }
        Node::Core(Subterm::InductType(ut)) => elaborate_induct_type(context, ut, term.extent())?,
        Node::Core(Subterm::Variant(uc)) => elaborate_variant(context, uc, term.extent())?,
        Node::Core(Subterm::StructType(st)) => elaborate_struct_type(context, st, term)?,
        Node::Core(Subterm::Struct(s)) => {
            context.awaiting(|context| elaborate_struct(context, s, term, &mode))?
        }
        Node::Transient(Transient::Struct(literal)) => {
            context.awaiting(|context| elaborate_written_struct(context, literal, term, &mode))?
        }
    };

    if let Mode::Check(expected) = &mode {
        let (rebuilt, type_) =
            insert_implicits_on_check(context, term, rebuilt, type_, &expected.type_)?;
        expect_elaborated(context, term, &rebuilt, &type_, expected)?;
        return Ok((rebuilt, type_));
    }

    Ok((rebuilt, type_))
}

/// An intrinsic type former written by its name and applied in full, every argument explicit, or a closed one written bare, as the node it is ([`intrinsic_former`]): what elaboration reads in its place. Read before it is elaborated, so its operands are checked against the node's own signature and no level of its name's instance is minted: `/sys/List/List.{c}(Nat)` stands at `Type c` where `ListType(Nat)` stands at its operand's level, and an instance minted and then dropped would leave its levels to close on nothing. `None` for any other term.
pub fn written_intrinsic_former(sys: &str, term: &Lowered) -> Option<Lowered> {
    let (head, operands) = match &**term {
        Node::Transient(Transient::Name(name)) => (name, Vec::new()),
        Node::Core(Subterm::Apply(apply))
            if apply
                .arguments
                .iter()
                .all(|argument| argument.plicity == Plicity::Explicit) =>
        {
            let Node::Transient(Transient::Name(name)) = &*apply.head else {
                return None;
            };
            (name, apply.params().cloned().collect())
        }
        _ => return None,
    };
    let node = Lowered::intrinsic(intrinsic_former(sys, head, &operands)?);

    Some(match term.extent() {
        Some(extent) => node.with_extent(extent),
        None => node,
    })
}

/// What elaboration writes for the declaration `name`, beside its type: the former it spells, or the declaration named where the context stands ([`declared`]) at the levels chosen here. A member of the group being elaborated stands at the group's own levels, which have no instance to choose. `None` for a name nothing declares, and for a member its own signature names; one another's signature names before it is settled is refused ([`Error::TypeNeedsItsRecursion`]).
pub fn reference(
    context: &mut Context,
    name: Global,
    extent: Option<Extent>,
) -> Result<Option<(Term, Term)>, Error> {
    let assumed = match context.group_member(&name) {
        Some(local) => {
            let settled = context.assumption(&local).cloned();
            if settled.is_none() && context.settles_another(&name) {
                return Err(Error::TypeNeedsItsRecursion {
                    member: name,
                    witness: None,
                });
            }

            settled.map(|type_| (type_, Universes::default()))
        }
        None => context.instantiate_declaration(&name, extent)?,
    };
    let Some((type_, universes)) = assumed else {
        return Ok(None);
    };
    let written = match spelled_former(context, name, &type_, &universes)? {
        Some(former) => former,
        None => declared(context, name, universes),
    };

    Ok(Some((written, type_)))
}

/// What elaboration writes for the method `method` named by its path, beside its type: its η-form as its concept's entries spell it ([`method_spelling`]), at an instance of the concept's levels chosen here, as an operator's method is read at one. A call of it is that form opened at the call's arguments ([`method_call`]), the projection off the witness the call fills. `None` where the concept's entries are not in hand, or declare no such method.
pub fn method_form(
    context: &mut Context,
    method: &Method,
    extent: Option<Extent>,
) -> Result<Option<(Term, Term)>, Error> {
    if context.concept(&method.concept).is_none() {
        return Ok(None);
    }
    let Some(record) = context.struct_decl(&method.concept).cloned() else {
        return Ok(None);
    };
    let Some((type_, form)) = method_spelling(method.concept, &record, &method.field) else {
        return Ok(None);
    };
    let occurrence = Occurrence {
        instantiated: method.concept,
        extent,
    };
    let (type_, universes) =
        context.instantiate_universe_bound(&record.universe_context, &type_, occurrence)?;
    let form = record
        .universe_context
        .read_at(&form, &universes)
        .map_err(Error::from)?;

    Ok(Some((form, type_)))
}

/// The type of the method `method` named by its path, at its concept's own levels: what a reader of a written head's type reads of it, as of a declaration's written type. `None` where the concept's entries are not in hand.
pub fn method_type(context: &Context, method: &Method) -> Option<Term> {
    context.concept(&method.concept)?;
    let record = context.struct_decl(&method.concept)?;

    method_spelling(method.concept, record, &method.field).map(|(type_, _)| type_)
}

/// What refuses `method`, where its concept's entries were read and gave no such method: the method's name where they are in hand, and otherwise what a name out of reach is refused by, a declaration not yet in hand recording its need.
fn missing_method(context: &Context, method: &Method) -> Error {
    let in_hand = context.concept(&method.concept).is_some()
        && context.struct_decl(&method.concept).is_some();

    match in_hand {
        true => Error::concept_without_method(method.concept, method.field.clone()),
        false => context.unbound_name(method.concept),
    }
}

/// The plicities of `field`'s concept's own parameters, which its methods take ahead of the witness. A call the compiler writes past them writes each, hidden members being written in order from the first of their run: one it leaves to the elaborator is a hole, a dictionary the concept is stated over among them, which resolution fills as it fills `use _`, and the witness is the slot past them, however many are witnesses. `Err` where the concept declares no such method, which is refused by the method's name, and where its entries are not in hand, answered as a written method's call answers it: a read of a declaration not yet in hand, one not yet finished or one kept and not yet published, records its need, which voids the attempt.
pub fn concept_parameters(context: &Context, field: ConceptMethod) -> Result<Vec<Plicity>, Error> {
    let method = Method::from(field);
    let Some(type_) = method_type(context, &method) else {
        return Err(missing_method(context, &method));
    };
    let count = context
        .struct_decl(&method.concept)
        .expect("a concept whose method's type is in hand is declared")
        .param_count();
    let Subterm::FuncType(function) = &*type_ else {
        unreachable!("a method's type takes its concept's parameters and its witness");
    };

    Ok(function.plicities().iter().copied().take(count).collect())
}

/// A call of a method's η-form `form` at `arguments`, one to each parameter of its one group: the form opened at them, the projection off the witness among them. `None` where `form` is no function taking exactly those.
///
/// **Each argument keeps where it was written**, as an operator's operands do. Opening a scope places what it puts in by the variable it replaces, and a variable of a form the compiler made was written nowhere, so the form is opened at a fresh variable for each argument and the arguments are put in their place after, a replacement keeping its own place. An argument with a loose index is opened at directly, being no value a substitution may carry.
pub fn method_call(context: &mut Context, form: &Term, arguments: &[&Term]) -> Option<Term> {
    let Subterm::Func(Func { telescope }) = &**form else {
        return None;
    };
    if telescope.len() != arguments.len() {
        return None;
    }
    if !arguments.iter().all(|argument| argument.closed()) {
        return Some(telescope.open(arguments));
    }
    let fresh = arguments
        .iter()
        .map(|_| context.fresh(None))
        .collect::<Vec<_>>();
    let variables = fresh.iter().map(Term::free_var).collect::<Vec<_>>();
    let opened = telescope.open(&variables.iter().collect::<Vec<_>>());
    let placed = fresh
        .into_iter()
        .zip(arguments.iter().map(|argument| (*argument).clone()))
        .collect::<Vec<_>>();

    Some(opened.substitute(&placed))
}

/// The declaration `name` named where the context stands, at `universes`: inside the group being elaborated a member is the local its group names it by, and any other declaration its instance.
pub fn declared(context: &Context, name: Global, universes: Universes) -> Term {
    match context.group_member(&name) {
        Some(local) => Term::free_var(&local),
        None => Term::instance(name, universes),
    }
}

/// What a type former's name is elaborated to, at an occurrence instantiated at `universes` whose type is `type_`: a nominal former's body as its entry spells it ([`former_spelling`]) at those levels — its η-form, one lambda to a call, or the node where it takes nothing — and an intrinsic former that takes an operand, written bare, as the lambda over that former at the domain its name's type states. Applied over its call, either is made as what the call reduces to ([`curios_core::former_eta`]), so no elaborated term holds a former's name. `None` for a name that is no former's.
///
/// The entry is read where the name's type already was, and no body is: a body read is a dependency the incremental record keeps.
fn spelled_former(
    context: &mut Context,
    global: Global,
    type_: &Term,
    universes: &Universes,
) -> Result<Option<Term>, Error> {
    // Spelled where the entry stands, and nothing of it copied: a record's entry holds its fields, which its former does not read.
    let spelled = match (context.induct_decl(&global), context.struct_decl(&global)) {
        (Some(family), _) => Some(former_spelling(
            global,
            family.universe_context(),
            family.arity(),
            family.result_sort(),
            true,
        )),
        (None, Some(record)) => Some(former_spelling(
            global,
            &record.universe_context,
            &record.arity,
            &record.result_sort,
            false,
        )),
        (None, None) => None,
    };
    if let Some((_, body)) = spelled {
        return Ok(Some(match universes.is_empty() {
            true => body,
            false => instantiate_universes(&body, universes).map_err(Error::from)?,
        }));
    }

    // An intrinsic former over one operand, its name's type a function of one parameter into a sort.
    let Subterm::FuncType(FuncType { telescope, .. }) = &**type_ else {
        return Ok(None);
    };
    if telescope.len() != 1 || !matches!(&**telescope.terminal(), Subterm::Sort(_)) {
        return Ok(None);
    }
    let Some(Entry { hint, domain, .. }) = telescope.cursor().entry() else {
        return Ok(None);
    };
    let binder = context.fresh(hint);
    let Some(former) = intrinsic_former(
        context.syntax().roots.sys,
        &global,
        &[Term::free_var(&binder)],
    ) else {
        return Ok(None);
    };

    Ok(Some(Term::func_marked(
        [(Plicity::Explicit, binder, domain)],
        Term::intrinsic(former),
    )))
}
