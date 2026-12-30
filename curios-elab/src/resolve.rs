//! Witness resolution: filling omitted `use`-plicity arguments (instance arguments). A goal is a metavariable standing in a `use` slot together with its (concept application) type. Resolution is deterministic, in strict order:
//!
//! 1. **Local scope, direct** — the `use` binders in Γ, innermost-first; first match wins (shadowing, like names). One that disagrees with what the call gives a part the goal leaves open, a function its type or a type the literal that waits for it, is no match, here or in step 2 ([`PartsGiven`]).
//! 2. **Local scope, superclass projection** — projections of local `use` binders through the (acyclic) superclass graph, breadth-first by depth; two matches at the same minimal depth are ambiguous.
//! 3. **Global table** — pure lookup by `(concept, tuple of the rigid heads of every parameter)`; a hit instantiates the witness's telescope (fresh metavariables for `@` binders, recursive goals for `use` premises) and unifies its result type against the goal. No projections here.
//! 4. **Flex head** — any parameter still headed by a metavariable, or reduced as far as one lets it be, parks the goal, woken when a watched metavariable solves. A function open so beneath its binder, `(A) => ?F(Bool, A)`, spells no key until what gives `?F` is read, and parks it too. One open in a part alone, `List(?T)`, has a key, and a call asks for it once its arguments are read ([`ask_witness_goal`]), so what a premise gives of it is what they do not say outright. The source of an embedding that no part of the item names is its target ([`OpenEmbedding`]), asked once the item is read whole.
//!
//! **A premise that cannot be decided yet parks the goal where it is asked.** Its type may wait on a metavariable though the goal's does not, `Key(Pick(?b))` against `Key(Nat)`, and may come to be the goal's once that solves. What stands after it answers only where it does not, so an answer taken meanwhile would move with the order a call's arguments are written in.
//!
//! A rigid, keyable head with no table entry is asked of the witnesses the unit declares, each known before it elaborates by the key its signature is spelled at ([`Keying`](curios_surface::Keying)): where one is spelled there and has not elaborated, the attempt needs it and is void ([`Context::need`]); where none is, the goal has no witness, and says so where it stands.
//!
//! **A goal is attempted only while its slot is open.** The slot is a metavariable like any other, so unification may solve it first — against an expected type or an argument's type that names a dictionary, as a type declared under a `use` premise does — and that solution is the answer: a value built under one dictionary is read under the same one. Resolving the goal anyway would write the table's entry over it, which the elaborator would accept and the certifier refuse, the argument's type no longer converting with the parameter's. Every door that commits a resolution asks first: the first attempt and a parked retry.
//!
//! **Rule 1 beating rule 3 is why a field's own premise cannot state a law about the *registered* witness.** A field whose own telescope takes `use C(A)` states its law over an arbitrary `C` rather than the one the program registered, so no witness can discharge it. What holds of a dictionary is stated over it instead: the concept takes it as a `use` premise, whose slot resolution fills where the concept is named, and a witness at a type is declared at the dictionary resolution finds there.

mod stated;
use stated::PartsGiven;
pub use stated::{Applied, FunctionAsked, Stated, function_stated, last_arguments, monad_of};
use stated::{Guess, guess_refused};

use {
    super::{
        ArgumentSlot, AtKey, BoundAt, Callee, Context, Derivable, EmbeddingDiagnosis, Error,
        HeldFrames, Joining, Look, Mode, Near, Need, Occurrence, Offer, OpenKey, Outcome,
        ParkedWork, Passage, Reported, Reporting, ShapeDiagnosis, Stop, Witness, attempt_discharge,
        called_at, convert_outcome, declared, derives, differ, elaborate, normalize,
        normalize_whole, pending, reduce_with, resolved_for_display, zonk_solved_term_metas,
    },
    crate::{SlotPositions, is_prop, member_applied, stuck_on_metavar},
    curios_common::{Mount, Plicity, Qualifier, Symbol, recurse},
    curios_core::{
        Advance, ArgumentSite, Bound, Build, CalleeId, ConceptDecl, Enter, Entry, Extent, Field,
        Free, Global, HeadKey, InductType, Instance, Intrinsic, Mention, Metavar, MetavarId, Proj,
        StructType, Subterm, Term, Traverse, UniverseContext, Universes, Visit, WitnessKey,
        WitnessOrigin, WitnessRole, project_literal,
    },
    curios_surface::{Lowered, Node, SyntaxName, Transient},
    std::{
        collections::{BTreeMap, BTreeSet, HashSet, VecDeque},
        ops::ControlFlow,
        slice,
    },
};

/// The outcome of one resolution attempt.
pub enum Resolution {
    /// A witness term for the goal; solutions its unification committed stay.
    Solved(Term),
    /// The goal's key is still flexible — park, watching its metavariables.
    Flex,
    /// The key is one a refused declaration's witness stood under: the goal is that refusal's dependent, and the caller withholds rather than reports.
    Poisoned,
    /// Definitely unresolvable: rigid non-keyable head, or a table hit whose remaining parameters do not unify. The caller reports `NoWitness`.
    NoMatch,
}

/// Whether `slot`, a bound's, is that of the library's door to the procedure, `prove()`: the proof is what its caller asks for, so there is none to write as its argument.
pub fn asks_for_its_bound(context: &Context, slot: &ArgumentSlot) -> bool {
    let door = Global::Authored(context.syntax().entailment.prove.authored());

    matches!(&slot.callee, Callee::Function(Mention::Declaration(name)) if *name == door)
}

/// The slot `site` states, as a report names it ([`callee`]).
pub fn slot_of(context: &Context, site: &ArgumentSite) -> ArgumentSlot {
    ArgumentSlot {
        callee: callee(context, &site.callee),
        binder: site.parameter.map(|name| name.as_str().to_string()),
        mark: site.plicity,
    }
}

/// Read an insertion provenance back into who it names ([`Callee`]). The discrimination is the [`CalleeId`]'s own, so this is a total match rather than a parse: an operator carries its [`InfixOp`](curios_common::InfixOp), and a witness carries the identity the coherence table is keyed by, which the report renames to a concept and key. Error-path only: the witness lookup scans the table.
pub fn callee(context: &Context, func: &CalleeId) -> Callee {
    match func {
        CalleeId::Operator(op) => {
            let method = context.syntax().operator_method(*op).method;
            Callee::Operator {
                op: *op,
                method: Global::Authored(method.concept.authored().member(method.field)),
            }
        }
        // A witness with no table entry is left as the bare identity: coherence has nothing to rename it by, and a report naming the global beats one naming nothing.
        CalleeId::Witness(name) => match name {
            Global::Witness(id) => id.spelled(),
            Global::Authored(_) => None,
        }
        .filter(|(concept, key)| {
            context
                .witness(concept, key)
                .is_some_and(|witness| witness.name == *name)
        })
        .map(|(concept, key)| Callee::Witness { concept, key })
        .unwrap_or_else(|| Callee::Function(Mention::Declaration(*name))),
        CalleeId::Constructor { owner, tag } => Callee::Constructor {
            owner: *owner,
            tag: tag.clone(),
        },
        CalleeId::Function(name) => Callee::Function(*name),
        // A method is reported by the path a program calls it at, as a function it calls is.
        CalleeId::Method { concept, field } => match concept.member(field) {
            Some(method) => Callee::Function(Mention::Declaration(method)),
            None => Callee::Anonymous,
        },
        CalleeId::Structure(name) => Callee::Structure(*name),
        CalleeId::Anonymous => Callee::Anonymous,
    }
}

/// The report that no witness answers `goal`, the goal of the slot `provenance` names, inserted at `site`: what the witness was needed for and what its shape missed are read off the goal where the report is made.
pub fn no_witness_error(
    context: &mut Context,
    goal: &Term,
    provenance: &WitnessOrigin,
    site: Option<&Extent>,
) -> Error {
    no_witness_at_guess(context, goal, provenance, None, site)
}

/// [`no_witness_error`], telling the guess the goal was refused for where one was ([`guess_refused`]).
fn no_witness_at_guess(
    context: &mut Context,
    goal: &Term,
    provenance: &WitnessOrigin,
    guess: Option<Guess>,
    site: Option<&Extent>,
) -> Error {
    let callee = callee(context, &provenance.func);
    let role = provenance.role.clone();
    let site = site.copied();
    let module = context.island().copied();
    let derived = derived_struct(&provenance.func, role.as_ref());
    // A program's closing type is reduced here, standing among the declarations it unfolds: the report is built once the refusal has let go of the frames that hold them. The goal is then asked of the reduct, which is what it reads as.
    let (goal, reduct) = match closing_reduct(context, goal) {
        Some((asked, reduct)) => (asked, Some(reduct)),
        None => (goal.clone(), None),
    };
    let reduced = reduct.is_some();
    let reduct = reduct.unwrap_or_else(|| goal.clone());

    pending(
        context,
        [&goal, &reduct],
        move |reporting, [goal, reduct]| {
            let need = diagnose_need(reporting, &goal, site.as_ref(), reduced.then_some(&reduct));
            // What closes a program is told by what a program ends in, which is that witness in words.
            let stands = matches!(&need, None | Some(Need::Embedding(_)));
            let near = diagnose_open(reporting, &goal)
                .map(Near::Open)
                .or_else(|| {
                    stands
                        .then(|| diagnose_at_key(reporting, &goal))
                        .flatten()
                        .map(Near::Declared)
                })
                .or_else(|| diagnose_shape(reporting, &goal, module.as_ref()).map(Near::Labeled));
            let wanted = resolved_for_display(reporting, &goal);
            let guessed = guess.and_then(|guess| guess.told(&wanted));
            let keyed =
                keyed_goal(reporting, &goal).map(|keyed| resolved_for_display(reporting, &keyed));
            // One variable a label across both, so the two read alike where only the key's reading tells them apart.
            let (wanted, keyed) = match (derived, keyed) {
                (Some(structure), Some(keyed)) => {
                    let [wanted, keyed] = fields_by_label(reporting, &structure, [wanted, keyed]);
                    (wanted, Some(keyed))
                }
                (Some(structure), None) => {
                    let [wanted] = fields_by_label(reporting, &structure, [wanted]);
                    (wanted, None)
                }
                (None, keyed) => (wanted, keyed),
            };
            let derivable = diagnose_derivation(reporting, &goal, module.as_ref());
            let stop = stop_of_key(reporting, &goal);
            let stopped = stop.map(|stop| Box::new(stop.told(reporting, &[&wanted])));
            let report = Error::no_witness(wanted, keyed, callee, role, need, near)
                .derivable(derivable)
                .guessed(guessed);
            match stopped {
                Some(stopped) => Error::Stopped {
                    stopped,
                    error: Box::new(report),
                },
                None => report,
            }
        },
    )
}

/// The struct a derivation reads the fields of, where `func` and `role` are those of a goal it wrote for one.
fn derived_struct(func: &CalleeId, role: Option<&WitnessRole>) -> Option<Global> {
    match (func, role) {
        (CalleeId::Function(Mention::Declaration(name)), Some(WitnessRole::Payload { .. })) => {
            Some(*name)
        }
        _ => None,
    }
}

/// Each of `goals` with each labeled field of `structure` read off a local that nobody named shown as its label, as the declaration writes an earlier field, by one variable a label across them all. A derivation reads a struct's fields off its method's parameter, which is such a local and stands in no text of the reader's.
fn fields_by_label<const N: usize>(
    context: &mut Reporting,
    structure: &Global,
    goals: [Term; N],
) -> [Term; N] {
    let Some(labels) = context.struct_decl(structure).map(|decl| {
        let labels = decl.fields().labels();
        labels.into_iter().map(str::to_string).collect::<Vec<_>>()
    }) else {
        return goals;
    };
    let fields = labels
        .iter()
        .map(|label| {
            (!label.is_empty()).then(|| Term::free_var(&context.fresh(Some(label.as_str()))))
        })
        .collect::<Vec<_>>();

    let structure = *structure;
    // Memoized on node identity: what a node is shown as is read off the node and the fixed list of fields alone.
    let mut visit = Visit::rewriting_shared(Box::new(move |_, term: &Term| match &**term {
        Subterm::Proj(Proj {
            head,
            field: Field::Struct(name, index),
        }) if *name == structure => match &**head {
            Subterm::Var(var) if var.as_free()?.hint().is_none() => {
                fields.get(*index).cloned().flatten()
            }
            _ => None,
        },
        _ => None,
    }));
    goals.map(|goal| goal.traverse(&mut visit))
}

/// When `goal` keys on a *labeled* tuple shape and the same key with every label dropped does have a witness, the shape-specific diagnosis its missing-witness report carries: the two keys, so the reader meets the rule — labels are part of a tuple type's identity — rather than a bare miss. That is the surprise keying on an anonymous shape has; every other way to miss the table is a miss for the ordinary reason. Error-path only; a diagnosis that cannot be computed is simply absent.
///
/// `module` is where the goal stood, which says whether the program may declare the witness it wants ([`may_declare`]).
fn diagnose_shape(
    context: &mut Reporting,
    goal: &Term,
    module: Option<&Qualifier>,
) -> Option<Box<ShapeDiagnosis>> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept_name, _, params) = as_concept_app(context, &goal)?;

    let mut wanted = Vec::with_capacity(params.len());
    for (_, param) in keyed(context, &concept_name, &params) {
        let head = reduce_with(context, param).ok()?;
        let KeyedBy::Head(head) = key_beneath(context, &head).ok()? else {
            return None;
        };
        wanted.push(head);
    }

    let bare: Vec<HeadKey> = wanted
        .iter()
        .map(|head| match head {
            HeadKey::TupleType(labels) => HeadKey::TupleType(vec![String::new(); labels.len()]),
            head => head.clone(),
        })
        .collect();

    // Equal keys mean nothing was dropped: no parameter is an anonymous shape, or every one is already bare, and the goal simply misses.
    if bare == wanted {
        return None;
    }

    let bare = WitnessKey::from(bare);
    context
        .witness_declared(&concept_name, &bare)
        .then_some(())?;
    let declarable =
        module.is_some_and(|module| may_declare(context, module, &concept_name, &wanted));

    Some(Box::new(ShapeDiagnosis::new(
        WitnessKey::from(wanted),
        bare,
        declarable,
    )))
}

/// How a program derives the witness `goal` wants, where it stands in `module` and the orphan rule takes one declared there ([`may_declare`]): a witness the compiler writes ([`derives`]), of the goal as it is where the type takes no arguments, and otherwise of the type at variables of its own.
fn diagnose_derivation(
    context: &mut Reporting,
    goal: &Term,
    module: Option<&Qualifier>,
) -> Option<Derivable> {
    let module = module?;
    let goal = reduce_with(context, goal).ok()?;
    let (concept, _, params) = as_concept_app(context, &goal)?;
    let key = reduce_with(context, params.first()?).ok()?;
    let head = HeadKey::of_whnf(&key)?;
    // A witness declared at the key already is one of another dictionary, or waits for a premise: a second is no answer.
    if !derives(context, &concept, &key, module)
        || !may_declare(context, module, &concept, slice::from_ref(&head))
        || context.witness_declared(&concept, &WitnessKey::from([head]))
    {
        return None;
    }

    let applied = match &*key {
        Subterm::InductType(InductType {
            params, indices, ..
        }) => !params.is_empty() || !indices.is_empty(),
        Subterm::StructType(StructType { params, .. }) => !params.is_empty(),
        _ => return None,
    };

    Some(match applied {
        true => Derivable::Applied,
        false => Derivable::Whole,
    })
}

/// `goal` as resolution looks it up: its concept at each parameter its key reads, reduced to its weak head as the key reads it, and at the rest as they stand. `None` where `goal` is no concept's application, and where the budget refuses a reduction, which the report then does not state.
fn keyed_goal(context: &mut Reporting, goal: &Term) -> Option<Term> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept, universes, params) = as_concept_app(context, &goal)?;
    let mut read = params.clone();
    for (position, param) in keyed(context, &concept, &params) {
        read[position] = reduce_with(context, param).ok()?;
    }

    Some(Term::struct_type_at(concept, universes, read))
}

/// What a parameter `goal`'s key reads comes to a stop at, where one does: no witness is declared at a type that stands for itself.
fn stop_of_key(context: &mut Context, goal: &Term) -> Option<Stop> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept, _, params) = as_concept_app(context, &goal)?;
    let read = keyed(context, &concept, &params)
        .into_iter()
        .map(|(_, param)| param.clone())
        .collect::<Vec<_>>();
    let mut look = Look::new(context);

    read.iter().find_map(|param| look.of(param))
}

/// When `goal`'s key holds an argument nothing inferred and a witness of its concept agrees with the key at every argument that is known, the half of its report that names the argument: the reader owes the argument, which would key the witness, and not a witness, which stands already. A key no witness agrees with misses for the ordinary reason. Error-path only; a diagnosis that cannot be computed is simply absent.
fn diagnose_open(context: &mut Reporting, goal: &Term) -> Option<Box<OpenKey>> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept_name, _, params) = as_concept_app(context, &goal)?;

    let mut known = Vec::with_capacity(params.len());
    for (_, param) in keyed(context, &concept_name, &params) {
        let head = reduce_with(context, param).ok()?;
        known.push(match key_beneath(context, &head).ok()? {
            KeyedBy::Head(head) => Some(head),
            KeyedBy::Open(_) => None,
            KeyedBy::Variable(_) | KeyedBy::Nothing => return None,
        });
    }
    let position = known.iter().position(Option::is_none)?;

    let answered = context
        .witness_keys(&concept_name)
        .into_iter()
        .map(|(key, _)| key)
        .find(|key| {
            key.heads().len() == known.len()
                && key
                    .heads()
                    .iter()
                    .zip(&known)
                    .all(|(head, wanted)| wanted.as_ref().is_none_or(|wanted| wanted == head))
        })?;

    Some(Box::new(OpenKey {
        concept: concept_name,
        position,
        answered,
    }))
}

/// The witness declared at the key of `goal`, which nothing answers, where one is ([`AtKey`]). `None` where none is declared there, and where it is a declaration that did not elaborate, which its own report tells.
fn diagnose_at_key(context: &mut Reporting, goal: &Term) -> Option<Box<AtKey>> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept, _, params) = as_concept_app(context, &goal)?;
    let mut heads = Vec::with_capacity(params.len());
    let mut positions = Vec::with_capacity(params.len());
    for (position, param) in keyed(context, &concept, &params) {
        let head = reduce_with(context, param).ok()?;
        let KeyedBy::Head(head) = key_beneath(context, &head).ok()? else {
            return None;
        };
        heads.push(head);
        positions.push(position);
    }
    let witness = context.witness(&concept, &WitnessKey::from(heads))?;
    let apart = context.retracting(|context| apart_in(context, &witness, &params, &positions));
    let open = apart.is_none() && context.any_unsolved([&goal]);

    Some(Box::new(AtKey {
        declared: resolved_for_display(context, &witness.signature).into(),
        module: witness.module,
        open,
        apart: apart.filter(|_| positions.len() > 1),
    }))
}

/// The first of `positions` at which `witness` and a goal of its key at `params` part, with the argument as each has it: the witness's once the arguments before it are the goal's. `None` where no argument is apart by itself. The caller holds the transaction, which what is minted and solved here goes with.
fn apart_in(
    context: &mut Reporting,
    witness: &Witness,
    params: &[Term],
    positions: &[usize],
) -> Option<(usize, [Reported; 2])> {
    let OpenedWitness { terminal, .. } = open_witness(context, witness, None).ok()?;
    let terminal = reduce_with(context, &terminal).ok()?;
    let (_, _, stated) = as_concept_app(context, &terminal)?;
    for (nth, position) in positions.iter().enumerate() {
        let (declared, wanted) = (stated.get(*position)?, params.get(*position)?);
        let declared = zonk_solved_term_metas(context, declared);
        if matches!(commit_match(context, &declared, wanted).ok()?, Probe::No) {
            let sides = [wanted, &declared];

            return Some((
                nth,
                sides.map(|side| resolved_for_display(context, side).into()),
            ));
        }
    }

    None
}

/// What the missing witness of `goal` was needed for, where its concept is one the compiler resolves for a form of its own ([`Need`]): an embedding, or what closes a program. `site` is where the goal was inserted, which an embedding's report reads what was written from.
fn diagnose_need(
    context: &mut Reporting,
    goal: &Term,
    site: Option<&Extent>,
    reduct: Option<&Term>,
) -> Option<Need> {
    diagnose_embedding(context, goal, site)
        .map(|diagnosis| Need::Embedding(Box::new(diagnosis)))
        .or_else(|| diagnose_closing(context, goal, reduct))
        .or_else(|| diagnose_joining(context, goal).map(Need::Joining))
}

/// The global `name` is, as a term a report spells by its reader's imports.
fn global(name: SyntaxName) -> Term {
    Term::instance(Global::Authored(name.authored()), Universes::default())
}

/// When `goal` is the registry's `Add` at `/std/Str`, the two functions that join text, for the report to name: `+` is no operator of text.
fn diagnose_joining(context: &mut Reporting, goal: &Term) -> Option<Box<Joining>> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept_name, _, params) = as_concept_app(context, &goal)?;
    let syntax = context.syntax();
    let Global::Authored(concept_path) = &concept_name else {
        return None;
    };
    if *concept_path != syntax.operator.add.concept.authored() {
        return None;
    }
    let [operand] = params.as_slice() else {
        return None;
    };
    let operand = reduce_with(context, operand).ok()?;
    let text = HeadKey::Nominal(Global::Authored(syntax.string.string.authored()));

    (HeadKey::of_whnf(&operand)? == text).then(|| {
        Box::new(Joining::new(
            global(syntax.report.str_concat),
            global(syntax.report.fmt_render),
        ))
    })
}

/// The type a program's closing term was asked at, where `goal` asks a `Program` witness of it, reduced where its head is one a reader writes, its parts normalized, beside the goal asked of it: the format a program's closing call did not finish reduces to the function it still is. Read where the refusal is raised, which stands among the declarations the type unfolds.
fn closing_reduct(context: &mut Context, goal: &Term) -> Option<(Term, Term)> {
    let goal = reduce_with(context, goal).ok()?;
    let Subterm::StructType(asked) = &*goal else {
        return None;
    };
    let mut asked = asked.clone();
    let (concept_name, _, params) = as_concept_app(context, &goal)?;
    let Global::Authored(concept_path) = &concept_name else {
        return None;
    };
    if *concept_path != context.syntax().program.execute.concept.authored() {
        return None;
    }
    let [closing] = params.as_slice() else {
        return None;
    };
    let reduced = reduce_with(context, closing).ok()?;
    if !matches!(
        &*reduced,
        Subterm::FuncType(_) | Subterm::InductType(_) | Subterm::StructType(_)
    ) {
        return None;
    }

    let reduct = normalize(context, reduced.clone()).unwrap_or(reduced);
    asked.params = vec![reduct.clone()];

    Some((Term::from(Subterm::StructType(asked)), reduct))
}

/// When `goal` is an application of the registry's `Program` concept, the type it was asked at, in display form, as `reduct` gives it where it reduces to a head a reader writes ([`closing_reduct`]): the type of a term that closes a program, which no witness executes — a description of a test among them, which only `curios test` runs.
fn diagnose_closing(context: &mut Reporting, goal: &Term, reduct: Option<&Term>) -> Option<Need> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept_name, _, params) = as_concept_app(context, &goal)?;
    let Global::Authored(concept_path) = &concept_name else {
        return None;
    };
    let syntax = context.syntax();
    if *concept_path != syntax.program.execute.concept.authored() {
        return None;
    }
    let [closing] = params.as_slice() else {
        return None;
    };
    let test = HeadKey::Nominal(Global::Authored(syntax.test.test_type.authored()));
    let tested = reduce_with(context, closing)
        .ok()
        .and_then(|closing| HeadKey::of_whnf(&closing))
        .is_some_and(|head| head == test);
    let shown = reduct.unwrap_or(closing);
    let type_ = Box::new(resolved_for_display(context, shown).into());

    Some(match tested {
        true => Need::Testing(type_),
        false => Need::Closing(type_),
    })
}

/// When `goal` is an application of the registry's `Lift` concept, the embedding-specific diagnosis its missing-witness report carries: the two monads in display form, whether the source is a monad at all, the premise that embeds one that is a variable, and any chain of declared edges between the pair — each fact the report needs to steer the fix (declare the edge, take the premise, fix the action, or spell the composite) without the reader reconstructing the table. Where the goal came from an auto-lift at `site`, the monads are the ones it named as written ([`EmbeddingSite`](crate::EmbeddingSite)), and so is the goal the report leads with. Error-path only; a diagnosis that cannot be computed is simply absent.
fn diagnose_embedding(
    context: &mut Reporting,
    goal: &Term,
    site: Option<&Extent>,
) -> Option<EmbeddingDiagnosis> {
    let goal = reduce_with(context, goal).ok()?;
    let (concept_name, _, params) = as_concept_app(context, &goal)?;
    let Global::Authored(concept_path) = &concept_name else {
        return None;
    };
    if *concept_path != context.syntax().lift.lift.concept.authored() {
        return None;
    }
    let [source, target] = params.as_slice() else {
        return None;
    };
    let source_whnf = reduce_with(context, source).ok()?;
    let target_whnf = reduce_with(context, target).ok()?;
    let [from, to] = [&source_whnf, &target_whnf].map(|monad| MonadHead::of(context, monad));
    let heads = [from.ok()?, to.ok()?];
    let [source_key, target_key] = heads
        .each_ref()
        .map(|head| head.as_ref().and_then(MonadHead::former));
    // Whether the source is a monad at all, as a `!` asks it ([`has_witness_at`]). A variable is one as far as its type says, and its `Monad` comes with the premise that embeds it.
    let monad_concept = Global::Authored(context.syntax().monad.bind.concept.authored());
    let source_is_monad = match &heads[0] {
        Some(former @ MonadHead::Former(_)) => {
            let found = has_witness_at(context, &monad_concept, slice::from_ref(former));

            !matches!(found, Ok(false))
        }
        Some(MonadHead::Variable(_)) => true,
        None => false,
    };
    let of_a_variable = heads
        .iter()
        .any(|head| matches!(head, Some(MonadHead::Variable(_))));

    // An edge that goes all the way is told as the witness it is ([`diagnose_at_key`]), so a way is a chain where it takes two edges or more.
    let (stands, chain) = match (source_key, target_key) {
        (Some(from), Some(to)) => {
            let key = WitnessKey::from([from.clone(), to.clone()]);
            let hops = lift_chain(context, &concept_name, from, to);
            let chain = match hops.len() {
                0 | 1 => Vec::new(),
                _ => hops,
            };

            (context.witness(&concept_name, &key).is_some(), chain)
        }
        _ => (false, Vec::new()),
    };

    let written = site
        .and_then(|extent| context.embedding_site(extent))
        .cloned();
    let sequenced = written.is_some();
    let [source, target] = [
        (written.as_ref().map(|site| &site.action), &source_whnf),
        (written.as_ref().map(|site| &site.region), &target_whnf),
    ]
    .map(|(written, solved)| {
        let monad = written.and_then(|written| written_monad(context, written, solved));

        resolved_for_display(context, monad.as_ref().unwrap_or(solved))
    });
    let action = written.as_ref().map(|site| site.action.clone());
    let edge = match &*goal {
        Subterm::StructType(struct_type) => {
            let mut struct_type = struct_type.clone();
            struct_type.params = vec![source.clone(), target.clone()];
            Some(Box::new(Term::from(Subterm::StructType(struct_type))))
        }
        _ => None,
    };
    let premise = edge.clone().filter(|_| source_is_monad && of_a_variable);
    let written_goal = edge.filter(|_| sequenced);

    let offer = match stands {
        // Where an edge is declared between the two the report names the edge, and what is no monad's is sequenced nowhere.
        true => None,
        false if !source_is_monad => Some(Box::new(Offer::Nowhere)),
        false => offered(
            context,
            &concept_name,
            action.as_ref(),
            [&source_whnf, &target_whnf],
            [source_key, target_key],
        ),
    };

    Some(EmbeddingDiagnosis::new(
        source,
        target,
        written_goal,
        premise,
        chain,
        offer,
        sequenced,
    ))
}

/// What the report on a missing edge of `lift` between two `monads`, `from` and `to` their keys, offers in its place ([`Offer`]): what takes the action to one its region sequences ([`passages`]), of the region's own monad where anything does and of one an edge carries there where nothing does, and the region that would sequence it as it stands. `action` is the action's type where a `!` runs it.
///
/// Whether the edge is one to declare is its author's to say, and the report names it whatever stands here.
fn offered(
    context: &mut Reporting,
    lift: &Global,
    action: Option<&Term>,
    monads: [&Term; 2],
    [from, to]: [Option<&HeadKey>; 2],
) -> Option<Box<Offer>> {
    let from = from?;
    let within = match to == Some(from) {
        true => Some(parted_within(context, lift, from, monads)?),
        false => None,
    };
    let formers = [Some(from), to];
    let mut taken = passages(context, action, monads, formers, None);
    if taken.is_empty() {
        taken = passages(context, action, monads, formers, Some(lift));
    }

    Some(Box::new(match within {
        Some([action, region]) => Offer::Within {
            action,
            region,
            passages: taken,
        },
        None => Offer::Elsewhere {
            family: WitnessKey::from([from.clone()]),
            passages: taken,
        },
    }))
}

/// The one argument in which two `monads` of the family `key` are apart, each a function of its value: `Nat` and `Str` in `(A) => Try(Nat, A)` and `(A) => Try(Str, A)`. `None` where a witness embeds the family in itself, where conversion tells the two apart in more than one argument or in none, and where that argument names the value.
fn parted_within(
    context: &mut Reporting,
    lift: &Global,
    key: &HeadKey,
    monads: [&Term; 2],
) -> Option<[Reported; 2]> {
    if context.witness_declared(lift, &WitnessKey::from([key.clone(), key.clone()])) {
        return None;
    }

    let value = context.fresh(None);
    let [action, region] = monads.map(|monad| {
        let applied = Term::apply(monad.clone(), [Term::free_var(&value)]);
        match &*reduce_with(context, &applied).ok()? {
            Subterm::InductType(InductType {
                params, indices, ..
            }) => Some(params.iter().chain(indices).cloned().collect::<Vec<_>>()),
            Subterm::StructType(StructType { params, .. }) => Some(params.clone()),
            _ => None,
        }
    });

    let mut apart = Vec::new();
    for pair in action?.into_iter().zip(region?) {
        if differ(context, &Term::type_ground(), &pair.0, &pair.1).ok()? {
            apart.push(pair);
        }
    }
    let [(action, region)] = apart.as_slice() else {
        return None;
    };
    if action.mentions_free(&value) || region.mentions_free(&value) {
        return None;
    }

    Some([action, region].map(|part| resolved_for_display(context, part).into()))
}

/// What takes an action of the monad `own` to one a region of the monad `region` sequences, both as functions of their value ([`monad_of`]) and `formers` the keys of the two, none for a variable: each function a unit in scope holds in the module of the action's family ([`Context::in_module_of`]) that the report's reader writes, that takes an action of the family and nothing else its caller writes ([`takes_alone`]), and that answers there an action of `region`, or, with `lift`, of a monad a declared edge of it carries into `region` ([`answered_on`]). `action` is the action's type, and `None` where an embedding written out records none, whose functions are asked of the family at a value of any type and their answers told as functions of it.
///
/// **Found by type.** The compiler names the language and no function of a library, so what a library's monad is taken along by is what its own declarations state, whichever library it is.
///
/// **A family the program declares is taken along by nothing here**: a declaration of the program that has not elaborated has no type to read, so what was found would move with the order the declarations elaborate in.
pub fn passages(
    context: &mut Reporting,
    action: Option<&Term>,
    [own, region]: [&Term; 2],
    [family, into]: [Option<&HeadKey>; 2],
    lift: Option<&Global>,
) -> Vec<Passage> {
    let Some(family) = family else {
        return Vec::new();
    };
    let HeadKey::Nominal(name) = family else {
        return Vec::new();
    };
    let value = context.fresh(Some("A"));
    let at_value = Term::apply(own.clone(), [Term::free_var(&value)]);
    let action = action.unwrap_or(&at_value);
    let functions = context
        .in_module_of(name)
        .scope
        .iter()
        .filter(|function| context.reader_writes(function))
        .copied()
        .collect::<Vec<_>>();
    let answers = context.with_frame(|context| {
        context.assume(&value, &Term::type_ground());
        functions
            .into_iter()
            .filter_map(|function| {
                let answer = context.asking(|context| {
                    context.with_frame(|context| {
                        let head = Lowered::written(function);
                        match takes_alone(context, &head, family)? {
                            true => answered_on(context, head, action, region, into, lift),
                            false => Ok(None),
                        }
                    })
                });

                Some((function, answer.ok().flatten()?))
            })
            .collect::<Vec<_>>()
    });

    answers
        .into_iter()
        .map(|(function, answer)| {
            let answer = match answer.mentions_free(&value) {
                true => {
                    Term::func_marked([(Plicity::Explicit, value, Term::type_ground())], answer)
                }
                false => answer,
            };

            Passage::new(
                Term::instance(function, Universes::default()),
                resolved_for_display(context, &answer),
            )
        })
        .collect()
}

/// Whether the function `head` names takes a value of `family` and nothing else its caller writes, and says of itself what it answers. One whose answer is a parameter of its own, as `Option/get`'s is, answers whatever the value holds, and says of no type that it is the one it takes the value to.
pub fn takes_alone(context: &mut Context, head: &Lowered, family: &HeadKey) -> Result<bool, Error> {
    let (called, type_) = elaborate(context, head, Mode::Infer)?;
    let function = called_at(context, &called, &type_)?;
    let marks = function.plicities();
    let mut written = Vec::new();
    let (_, answer) = function
        .telescope
        .walk_producing::<_, Error>(|slot, hint, domain| {
            let binder = context.fresh(hint);
            context.assume(&binder, &domain);
            if marks[slot] == Plicity::Explicit {
                written.push(domain);
            }

            Ok(Term::free_var(&binder))
        })?;
    let [written] = written.as_slice() else {
        return Ok(false);
    };
    // Most of a module takes something else, so what a function answers is read of those alone that take a value of the family.
    let written = reduce_with(context, written)?;
    if HeadKey::of_whnf(&written).as_ref() != Some(family) {
        return Ok(false);
    }
    let answer = reduce_with(context, &answer)?;

    Ok(HeadKey::of_whnf(&answer).is_some())
}

/// The type of a call of `head` on an action of type `action`, elaborated as the reader's own call is, where it is an action a region of the monad `region` sequences, `into` its key: of that monad, whatever of it the call left open then settled by it, or, with `lift`, of another a declared edge of it carries there. `None` too where that type names the action, which a report spells by no name.
fn answered_on(
    context: &mut Context,
    head: Lowered,
    action: &Term,
    region: &Term,
    into: Option<&HeadKey>,
    lift: Option<&Global>,
) -> Result<Option<Term>, Error> {
    let given = context.fresh(None);
    context.assume(&given, action);
    let call = Lowered::apply(head, vec![Lowered::free_var(&given)]);
    let (_, answer) = elaborate(context, &call, Mode::Infer)?;
    let reduced = reduce_with(context, &answer)?;
    let Some(monad) = monad_of(context, &reduced, &Term::type_ground())? else {
        return Ok(None);
    };

    let value = context.fresh(None);
    context.assume(&value, &Term::type_ground());
    let [here, there] =
        [&monad, region].map(|monad| Term::apply(monad.clone(), [Term::free_var(&value)]));
    // The monad's former is the one the type it was read off is of.
    let sequenced = matches!(commit_match(context, &here, &there)?, Probe::Yes)
        || match (lift, HeadKey::of_whnf(&reduced), into) {
            (Some(lift), Some(from), Some(into)) if from != *into => {
                context.witness_declared(lift, &WitnessKey::from([from, into.clone()]))
            }
            _ => false,
        };
    let answer = zonk_solved_term_metas(context, &answer);

    Ok((sequenced && !answer.mentions_free(&given)).then_some(answer))
}

/// What tells one monad from another where neither is compared whole: the former it applies, which a declared witness is keyed by, or the variable it is, whose witnesses are premises.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MonadHead {
    Former(HeadKey),
    Variable(Free),
}

impl MonadHead {
    /// The head of `whnf`, weak-head normal: an action's type, or a monad as a function of its value, read beneath its binders ([`key_beneath`]). `None` where it applies neither a former nor a variable of the scope, and where its head is still open.
    pub fn of(context: &mut Context, whnf: &Term) -> Result<Option<Self>, Error> {
        Ok(match key_beneath(context, whnf)? {
            KeyedBy::Head(former) => Some(Self::Former(former)),
            KeyedBy::Variable(name) => Some(Self::Variable(name)),
            KeyedBy::Open(_) | KeyedBy::Nothing => None,
        })
    }

    /// The former, where it is one: what a declared witness is keyed by.
    pub fn former(&self) -> Option<&HeadKey> {
        match self {
            Self::Former(former) => Some(former),
            Self::Variable(_) => None,
        }
    }
}

/// Whether a witness of `concept` stands at `heads` where the context does: one declared there, elaborated or not, or one a premise in scope is, or reaches through a superclass ([`premise_where`]).
///
/// **By the heads alone, and never by resolving.** What asks it goes on to resolve the witness, or is a lint or a report, which may make no declaration wait for another's witness and consume no parked goal. So a witness that stands and does not fit the parameters as they are applied, or whose own premise fails, is what a use of it reports.
///
/// [`Error::Poisoned`] where the one that would decide it may be a witness the parser could not read.
pub fn has_witness_at(
    context: &mut Context,
    concept: &Global,
    heads: &[MonadHead],
) -> Result<bool, Error> {
    let formers = heads
        .iter()
        .map(|head| head.former().cloned())
        .collect::<Option<Vec<_>>>();
    if let Some(formers) = &formers
        && context.witness_declared(concept, &WitnessKey::from(formers.clone()))
    {
        return Ok(true);
    }

    let premises = context.witness_scope().cloned().collect::<Vec<_>>();
    let given = premise_where(context, &premises, |context, type_| {
        let type_ = reduce_with(context, type_)?;
        let Some((stated, _, params)) = as_concept_app(context, &type_) else {
            return Ok(false);
        };
        if stated != *concept {
            return Ok(false);
        }
        let mut read = Vec::with_capacity(heads.len());
        for (_, param) in keyed(context, concept, &params) {
            let param = reduce_with(context, param)?;
            read.push(MonadHead::of(context, &param)?);
        }

        Ok(read.iter().map(Option::as_ref).eq(heads.iter().map(Some)))
    })?;
    if given.is_some() {
        return Ok(true);
    }

    match formers.is_some_and(|formers| may_be_lost(context, concept, &formers)) {
        true => Err(Error::Poisoned),
        false => Ok(false),
    }
}

/// Whether `Monad/lift` written out could carry an action of a type of the former `own` to where one of the former `wanted` is expected: where an edge stands between the two ([`has_witness_at`]), or a program declaring in `module` may declare it ([`may_declare`]). A monad that is a variable has no key, and an edge of it is a premise its function may take.
pub fn may_embed(
    context: &mut Context,
    module: Option<&Qualifier>,
    [own, wanted]: [Option<&HeadKey>; 2],
) -> Result<bool, Error> {
    let (Some(own), Some(wanted)) = (own, wanted) else {
        return Ok(true);
    };
    let lift = Global::Authored(context.syntax().lift.lift.concept.authored());
    let heads = [own.clone(), wanted.clone()];
    if module.is_some_and(|module| may_declare(context, module, &lift, &heads)) {
        return Ok(true);
    }

    has_witness_at(context, &lift, &heads.map(MonadHead::Former))
}

/// `monad`, a function of its value ([`monad_of`]), as `written` spells it, a type of it that applies a name: `(A) => Parse(Str, A)` for `Parse(Str, Byte)`, whose reduct names what `Parse` is defined as, and the name itself where the value is all it is applied to, `M` for `M(Nat)`. Which argument of the name is the value is `monad`'s to say: the one the name applied to a value there is `monad` at that value. `None` where `written` applies no name, a nominal type being spelled by its reduct already, and where no one argument is the value.
pub fn written_monad(context: &mut Context, written: &Term, monad: &Term) -> Option<Term> {
    let Subterm::Apply(apply) = &**written else {
        return None;
    };
    if !matches!(&*apply.head, Subterm::Var(var) if var.as_free().is_some())
        && !matches!(&*apply.head, Subterm::Instance(_))
    {
        return None;
    }

    context.with_frame(|context| {
        let binder = context.fresh(None);
        context.assume(&binder, &Term::type_ground());
        let value = Term::free_var(&binder);
        let at_value = Term::apply(monad.clone(), [value.clone()]);

        apply
            .plicities()
            .enumerate()
            .filter(|(_, plicity)| *plicity == Plicity::Explicit)
            .find_map(|(position, _)| {
                let mut stated = apply.clone();
                stated.arguments[position].term = value.clone();
                let stated = Term::from(Subterm::Apply(stated));

                matches!(probe_match(context, &stated, &at_value), Ok(Probe::Yes)).then(|| {
                    match apply.arguments.len() {
                        1 => apply.head.clone(),
                        _ => Term::func_marked(
                            [(Plicity::Explicit, binder, Term::type_ground())],
                            stated,
                        ),
                    }
                })
            })
    })
}

/// The name `head` is: a binder, or a declaration as it is written or at the instance elaboration chose.
pub fn lowered_mention(head: &Lowered) -> Option<Mention> {
    match &**head {
        Node::Core(Subterm::Var(var)) => var.as_free().copied().map(Mention::Local),
        Node::Core(Subterm::Instance(Instance { name, .. }))
        | Node::Transient(Transient::Name(name)) => Some(Mention::Declaration(*name)),
        _ => None,
    }
}

/// A shortest chain of declared `Lift` edges from `from` to `to`, each hop rendered as its key and declaring module — breadth-first over the keys the concept's witnesses stand under, elaborated or not, so the result is minimal and the same whenever it is asked.
fn lift_chain(
    context: &Context,
    lift: &Global,
    from: &HeadKey,
    to: &HeadKey,
) -> Vec<(String, Qualifier)> {
    let mut edges: Vec<(HeadKey, HeadKey, String, Qualifier)> = Vec::new();
    for (key, module) in context.witness_keys(lift) {
        let [m, n] = key.heads() else {
            continue;
        };
        edges.push((m.clone(), n.clone(), key.to_string(), module));
    }

    let mut parents: BTreeMap<HeadKey, usize> = BTreeMap::new();
    let mut queue = VecDeque::from([from.clone()]);
    while let Some(node) = queue.pop_front() {
        if node == *to {
            break;
        }
        for (index, (m, n, _, _)) in edges.iter().enumerate() {
            if *m == node && !parents.contains_key(n) && *n != *from {
                parents.insert(n.clone(), index);
                queue.push_back(n.clone());
            }
        }
    }

    let mut hops = Vec::new();
    let mut node = to.clone();
    while let Some(&index) = parents.get(&node) {
        let (m, _, pair, module) = &edges[index];
        hops.push((pair.clone(), *module));
        node = m.clone();
    }
    if node != *from {
        return Vec::new();
    }
    hops.reverse();
    hops
}

/// The unsolved metavariable that heads the (reduced) term, where one does — including a stuck application of one, the higher-kinded case (`?M(?A)`).
fn flex_head(context: &Context, term: &Term) -> Option<MetavarId> {
    match &**term {
        Subterm::Metavar(Metavar { id, .. }) => {
            context.metavar_solution(*id).is_none().then_some(*id)
        }
        Subterm::Apply(apply) => flex_head(context, &apply.head),
        _ => None,
    }
}

/// The goal type as a concept application: its (reduced) `StructType` name and parameters, when that name is a registered concept.
fn as_concept_app(context: &Context, goal_whnf: &Term) -> Option<(Global, Universes, Vec<Term>)> {
    let Subterm::StructType(StructType {
        name,
        universes,
        params,
    }) = &**goal_whnf
    else {
        return None;
    };
    context
        .concept(name)
        .map(|_| (*name, universes.clone(), params.clone()))
}

pub enum Probe {
    Yes,
    No,
    Undecided,
}

impl From<Outcome> for Probe {
    fn from(outcome: Outcome) -> Self {
        match outcome {
            Outcome::Converts => Self::Yes,
            Outcome::Mismatch(_) => Self::No,
            Outcome::Blocked(_) => Self::Undecided,
        }
    }
}

impl Probe {
    /// What two questions held together come to: apart where one is, and undecided where one is and neither is apart.
    fn and(self, other: Self) -> Self {
        match (self, other) {
            (Self::No, _) | (_, Self::No) => Self::No,
            (Self::Yes, Self::Yes) => Self::Yes,
            _ => Self::Undecided,
        }
    }
}

/// What comparing `candidate` with `goal` comes to. A comparison that runs out is told over what it had solved, which whoever tried it takes back.
fn compared(context: &mut Context, candidate: &Term, goal: &Term) -> Result<Outcome, Error> {
    convert_outcome(context, &Term::type_ground(), candidate, goal).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            let [candidate, goal] =
                [candidate, goal].map(|side| zonk_solved_term_metas(context, side));

            Error::convert_exhausted(candidate, goal, refusal)
        })
    })
}

/// Whether `candidate` converts with `goal`, *without* committing: solutions the comparison lands are rolled back regardless of the verdict. Used to test every same-depth superclass projection before committing the unique match.
fn probe_match(context: &mut Context, candidate: &Term, goal: &Term) -> Result<Probe, Error> {
    let outcome = context.retracting(|context| compared(context, candidate, goal))?;

    Ok(Probe::from(outcome))
}

/// Like [`probe_match`], but a positive verdict keeps its solutions — the unification is what pins the goal's open parameters to the candidate's.
fn commit_match(context: &mut Context, candidate: &Term, goal: &Term) -> Result<Probe, Error> {
    let outcome = context.kept_where(
        |context| compared(context, candidate, goal),
        |outcome| matches!(outcome, Outcome::Converts),
    )?;

    Ok(Probe::from(outcome))
}

/// Whether an argument of a concept's application is open at its head, or stuck on what is: it has nothing to be keyed by yet, and a premise matched with it would give the whole of it.
fn open_at_a_head(context: &mut Context, params: &[Term]) -> Result<bool, Error> {
    for param in params {
        let head = reduce_with(context, param)?;
        if flex_head(context, &head).is_some() || stuck_on_metavar(context, &head) {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Whether `goal` has every head it is keyed by and holds beneath them what a standing term has yet to settle, the `T` of `Named(List(T))`: what answers it would give that.
fn open_beneath_its_heads(context: &mut Context, goal: &Term) -> Result<bool, Error> {
    let spelled = zonk_solved_term_metas(context, goal);
    if !context.awaits_any(&spelled) {
        return Ok(false);
    }
    let reduced = reduce_with(context, &spelled)?;
    let Some((_, _, params)) = as_concept_app(context, &reduced) else {
        return Ok(false);
    };

    Ok(!open_at_a_head(context, &params)?)
}

/// Run the resolution algorithm for `goal`, the goal of the slot `why` names where a slot asks. `origin` anchors extents and parked premise goals. Solutions committed by a successful match stay in force.
pub fn resolve_witness(
    context: &mut Context,
    goal: &Term,
    why: Option<&WitnessOrigin>,
    origin: &Lowered,
) -> Result<Resolution, Error> {
    match witness_for(context, goal, why)? {
        Ok((witness, goal)) => instantiate(context, &witness, &goal, origin),
        Err(answer) => Ok(answer),
    }
}

// Kept apart from `resolve_witness`, its one caller: all it works out has ended before a premise is looked for, and folded in it would be paid at every level of that search, as `curios_common::recurse` states.
/// The witness declared at the key of `goal`, with the goal at its weak head, or what the goal comes to where none is to be instantiated: a binder in scope answers it, it waits, or nothing stands for it. `why` names the slot that asks, where one does.
#[inline(never)]
fn witness_for(
    context: &mut Context,
    goal: &Term,
    why: Option<&WitnessOrigin>,
) -> Result<Result<(Witness, Term), Resolution>, Error> {
    let goal_whnf = reduce_with(context, goal)?;

    // A goal whose whole type is still a hole offers nothing to match on.
    if flex_head(context, &goal_whnf).is_some() {
        return Ok(Err(Resolution::Flex));
    }

    let concept_app = as_concept_app(context, &goal_whnf);

    // Step 4 gates steps 1–3 for concept goals: a flex parameter must park rather than match eagerly, or an in-scope binder of the same concept would overcommit the hole (`Show(?T)` grabbing a local `Show(Nat)` while `?T` was headed for `Bytes`). Every parameter gates — a first-param-only gate would let `Into(Nat, ?B)` reach the table with an incomplete key and wrongly defer. A parameter stuck on a metavariable gates as one headed by it does: `Key(Pick(?b))`, over a `Pick` that matches on `?b`, has no head to key by until the argument that gives `b` is read, and going on to the table would refuse the goal one argument early.
    if let Some((_, _, params)) = &concept_app
        && open_at_a_head(context, params)?
    {
        return Ok(Err(Resolution::Flex));
    }

    // A non-concept goal still carrying holes is likewise premature.
    if concept_app.is_none() && context.any_unsolved([&goal_whnf]) {
        return Ok(Err(Resolution::Flex));
    }

    // Step 1: local `use` binders, innermost-first, first match wins.
    //
    // Binder names are globally fresh and unique, so a name that stands in the scope twice denotes the *same* binder; dedup by name (the retained occurrence is arbitrary but identical) to keep the superclass search from reporting a projection against itself as ambiguous.
    let mut binders = context.witness_scope().cloned().collect::<Vec<_>>();
    let mut seen = HashSet::new();
    binders.retain(|(name, _)| seen.insert(*name));
    let given = match &concept_app {
        Some((_, _, params)) if !binders.is_empty() => PartsGiven::beneath(context, params)?,
        _ => PartsGiven::default(),
    };
    for (name, type_) in binders.iter().rev() {
        if given.refuse(context, type_, &goal_whnf)? {
            continue;
        }
        match commit_match(context, type_, &goal_whnf)? {
            Probe::Yes => return Ok(Err(Resolution::Solved(Term::free_var(name)))),
            Probe::Undecided => return Ok(Err(Resolution::Flex)),
            Probe::No => {}
        }
    }

    // Steps 2–3 need a concept goal; anything else has no projections and no table to consult.
    let Some((concept_name, _, params)) = concept_app else {
        return Ok(Err(Resolution::NoMatch));
    };
    // Step 2: superclass projections of local binders, breadth-first by depth. The graph is acyclic (checked at registration), so this is finite; two matches at the same minimal depth are ambiguous.
    let mut frontier: Vec<Reached> = Vec::new();
    for (premise, (name, type_)) in binders.iter().enumerate() {
        let reduced = reduce_with(context, type_)?;
        if as_concept_app(context, &reduced).is_some() {
            frontier.push(Reached {
                term: Term::free_var(name),
                type_: type_.clone(),
                premise,
            });
        }
    }

    while !frontier.is_empty() {
        let mut next = Vec::new();
        let mut matched: Vec<Reached> = Vec::new();

        for node in &frontier {
            for projection in superclass_projections(context, node)? {
                let probe = match given.refuse(context, &projection.type_, &goal_whnf)? {
                    true => Probe::No,
                    false => probe_match(context, &projection.type_, &goal_whnf)?,
                };
                match probe {
                    Probe::Yes => matched.push(projection.clone()),
                    Probe::Undecided => return Ok(Err(Resolution::Flex)),
                    Probe::No => {}
                }
                next.push(projection);
            }
        }

        match matched.len() {
            0 => {}
            1 => {
                let projection = matched.into_iter().next().expect("one projection matched");
                // Re-run committing: the probe rolled its solutions back.
                match commit_match(context, &projection.type_, &goal_whnf)? {
                    Probe::Yes => return Ok(Err(Resolution::Solved(projection.term))),
                    _ => unreachable!("a probed match commits deterministically"),
                }
            }
            // Each match is named by the premise it is reached from, which the reader wrote: the projection spells a binder no program names, and stands beside it by what it reaches. The frontier is seeded as the premises are written and each node's projections as its superclasses are, so the matches stand in the order the reader wrote their paths.
            _ => {
                let (one, one_type) = &binders[matched[0].premise];
                let (another, another_type) = &binders[matched[1].premise];
                let apart = one != another;
                return Err(pending(
                    context,
                    [
                        &goal_whnf,
                        one_type,
                        another_type,
                        &matched[0].type_,
                        &matched[1].type_,
                    ],
                    move |reporting, [goal, one, another, one_reached, another_reached]| {
                        Error::ambiguous_witness(
                            resolved_for_display(reporting, &goal),
                            resolved_for_display(reporting, &one),
                            apart.then(|| resolved_for_display(reporting, &another)),
                            [
                                resolved_for_display(reporting, &one_reached),
                                resolved_for_display(reporting, &another_reached),
                            ],
                        )
                    },
                ));
            }
        }

        frontier = next;
    }

    // Step 3: the global table — pure lookup by (concept, tuple of every parameter head), a dictionary the concept takes being no part of the key: the witness found is declared at one, which the goal's is held to where the two are unified.
    let mut reduced = Vec::with_capacity(params.len());
    for (_, param) in keyed(context, &concept_name, &params) {
        reduced.push(reduce_with(context, param)?);
    }
    // The key as the goal spells it: where a witness stands at it, nothing more is read.
    let spelled = reduced
        .iter()
        .map(HeadKey::spelled_beneath)
        .collect::<Option<Vec<_>>>()
        .filter(|heads| !heads.is_empty())
        .map(WitnessKey::from);
    if let Some(key) = &spelled
        && let Some(witness) = context.witness(&concept_name, key)
    {
        return Ok(Ok((witness, goal_whnf)));
    }
    // None stands there, or the goal spells no key: a parameter that is a function is read beneath its binders, where its body may compute a former it does not name.
    let mut heads = Vec::with_capacity(reduced.len());
    let mut open = false;
    for head in &reduced {
        match key_beneath(context, head)? {
            KeyedBy::Head(head) => heads.push(head),
            KeyedBy::Open(_) => open = true,
            KeyedBy::Variable(_) | KeyedBy::Nothing => return Ok(Err(Resolution::NoMatch)),
        }
    }
    // Open beneath its binder, `(A) => ?F(Bool, A)`, a function has no key until the argument that gives `F` is read, and "none" is no answer meanwhile.
    if open {
        return Ok(Err(Resolution::Flex));
    }
    // A concept with nothing to key on.
    if heads.is_empty() {
        return Ok(Err(Resolution::NoMatch));
    }
    let key = WitnessKey::from(heads);

    // The key the goal spells was asked above, and is asked once.
    let found = match spelled.as_ref() == Some(&key) {
        true => None,
        false => context.witness(&concept_name, &key),
    };
    let Some(witness) = found else {
        // No entry is no answer while a witness the unit declares is spelled at the key: the attempt needs it, and what it would conclude without it is void. Asked before the poison, which a refused witness leaves at a key another may still register at.
        if context.witness_unfinished(&concept_name, &key, why) {
            return Err(Error::Unfinished);
        }
        // A recursion's witnesses register once every type of it is settled, so one the attempt declares is missing only where one of those types is read.
        if let Some(member) = context.witness_pending(&concept_name, &key)
            && context.settles_another(&member)
        {
            return Err(Error::TypeNeedsItsRecursion {
                member,
                witness: Some((concept_name, key)),
            });
        }
        return Ok(Err(match withheld_at(context, &concept_name, &key) {
            true => Resolution::Poisoned,
            false => Resolution::NoMatch,
        }));
    };

    Ok(Ok((witness, goal_whnf)))
}

/// Whether a witness of `goal` resolves where the context stands, with everything it rests on: asked as the check of a term that names the witness asks, as an oracle, so the two answer alike. What the question solved is rolled back ([`Context::asking`]).
///
/// **Undecided is not resolved.** Where the goal, a premise or a witness's own bound still waits, the question has not been answered ([`Error::Undecided`]). What it waits on is the statement's or the scope's, and what was refused for it is asked again once that is solved.
///
/// **A refused declaration's witness is not a missing one.** Where the witness, or one it rests on at whatever depth, was itself refused, or may be one the parser could not read, what asked is that refusal's dependent and raises [`Error::Poisoned`], as a program that names the witness's method does.
pub fn resolves(context: &mut Context, goal: &Term, origin: &Lowered) -> Result<bool, Error> {
    let found = context.asking(|context| resolve_witness(context, goal, None, origin));
    let found = match found {
        Ok(Resolution::Poisoned) => return Err(Error::Poisoned),
        Err(error) if matches!(error.raised(), Error::Poisoned) => return Err(error),
        found => curios_core::Probe::probed(found)?,
    };

    Ok(matches!(found, Some(Resolution::Solved(_))))
}

/// What a goal's parameter gives the goal's key.
enum KeyedBy {
    Head(HeadKey),
    /// Nothing yet: it is stuck on a metavariable, and what solves that gives it a head. The metavariable is a family's, where it is one that heads what stands there, `?F(Bool, A)`.
    Open(Option<MetavarId>),
    /// A variable of the scope, applied or bare, which heads no key: its witnesses are premises.
    Variable(Free),
    /// Nothing at all: a function type, a call nothing unfolds, or a function that hands back a value of its own, `(A) => A`.
    Nothing,
}

/// The key of a goal's parameter at its weak-head form `head`, a function read beneath its binders.
///
/// [`HeadKey::spelled_beneath`] reads a function's body as it stands, since weak-head reduction stops at a binder, and the body spells its former only where it was written as one. One that reaches the former through a definition, `(A) => f(Nat, A)`, names the definition; and one a closed run built, which evaluates what it substitutes, applies the former's value and names nothing, where the same function built by substitution names the former. Read at its own weak-head form beneath the binders, the body gives the key conversion holds the goal to, whichever reduction spelled the function.
///
/// A type of the item being declared is the item's local there, which spells no key, and is keyed as the declaration it will be ([`member_applied`]): a witness declared at it is found unfinished, and the two are told as the cycle they are. A definition of its group is keyed so as well, and no witness is declared at one.
///
/// **What reads a monad's head reads it here** ([`MonadHead::of`]), a premise's, an action's and a region's alike, so an alias is taken for what it is a name of wherever a monad is asked for, and two heads compared were read one way. Resolution asks only where no witness stands at the key the goal spells, so a goal that names its former reads the table and nothing more.
fn key_beneath(context: &mut Context, head: &Term) -> Result<KeyedBy, Error> {
    let Subterm::Func(func) = &**head else {
        let key = HeadKey::of_whnf(head).or_else(|| {
            member_applied(context.group_members(), head).map(|(name, _)| HeadKey::Nominal(*name))
        });

        return Ok(match key {
            Some(key) => KeyedBy::Head(key),
            None if stuck_on_metavar(context, head) => KeyedBy::Open(flex_head(context, head)),
            None => match head.head_name() {
                Some(Mention::Local(name)) => KeyedBy::Variable(name),
                Some(Mention::Declaration(_)) | None => KeyedBy::Nothing,
            },
        });
    };

    context.with_frame(|context| {
        let mut opened = Vec::new();
        let mut cursor = func.telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            opened.push(context.advance_assumed(&mut cursor, &domain));
        }
        let body = cursor.body().expect("a cursor past every entry");
        let reduced = reduce_with(context, &body)?;

        Ok(match key_beneath(context, &reduced)? {
            KeyedBy::Variable(name) if opened.contains(&name) => KeyedBy::Nothing,
            key => key,
        })
    })
}

/// What step 2's search reaches: a local `use` premise, or a superclass projection reached from one, with its type and the premise it is reached from among the binders the search read. A node is made with all three in hand, so no reader derives one of them again from the term.
#[derive(Clone)]
struct Reached {
    term: Term,
    type_: Term,
    premise: usize,
}

/// The immediate superclass projections of `node`, whose type reduces to a concept application: one per `use`-marked field, at the field's type.
fn superclass_projections(context: &mut Context, node: &Reached) -> Result<Vec<Reached>, Error> {
    let reduced = reduce_with(context, &node.type_)?;
    let Subterm::StructType(StructType {
        name,
        universes,
        params,
    }) = &*reduced
    else {
        return Ok(Vec::new());
    };
    if context.concept(name).is_none() {
        return Ok(Vec::new());
    }
    let struct_decl = context
        .struct_decl(name)
        .cloned()
        .expect("a concept is declared beside its structure's record");

    let arity = struct_decl
        .universe_context
        .read_at(&struct_decl.arity, universes)?;
    let telescope = arity.open(&params.iter().collect::<Vec<_>>());
    // An edge is a `use` field of the concept's telescope, so where the edges stand is the telescope's to say.
    let mut out = Vec::new();
    for (index, mark) in telescope.marks().into_iter().enumerate() {
        if mark != Plicity::Witness {
            continue;
        }
        let field_type = telescope
            .clone()
            .field_type_from(&node.term, &Field::Struct(*name, index))
            .expect("a field's position is within its telescope");
        out.push(Reached {
            term: Term::proj_struct(node.term.clone(), *name, index),
            type_: field_type,
            premise: node.premise,
        });
    }

    Ok(out)
}

/// `term` read through the metavariables that are solved at its head.
fn solved(context: &Context, term: &Term) -> Term {
    let mut term = term.clone();
    while let Subterm::Metavar(metavar) = &*term
        && let Some(solution) = context.resolve_metavar(metavar)
    {
        term = solution;
    }

    term
}

/// What a goal's type `asked` names of the premises `slots` a witness's head `own` builds its dictionaries from, added to `named`: the two read former by former, a parameter that is a type read in turn and one that is a dictionary read by the witnesses it applies ([`named_through_witnesses`]). Two types that are not one former applied name nothing, and are left to the unification that follows.
fn named_through_formers(
    context: &mut Context,
    own: &Term,
    asked: &Term,
    slots: &[MetavarId],
    named: &mut Vec<(MetavarId, Term)>,
) -> Result<(), Error> {
    let own = reduce_with(context, own)?;
    let asked = reduce_with(context, asked)?;
    // The mark each parameter of the former is declared under: a structure's or a concept's, or an inductive family's.
    let (marks, own, asked) = match (&*own, &*asked) {
        (Subterm::StructType(own), Subterm::StructType(asked)) if own.name == asked.name => (
            context
                .struct_decl(&own.name)
                .expect("a former a term in hand names is in hand")
                .arity
                .marks(),
            own.params.clone(),
            asked.params.clone(),
        ),
        (Subterm::InductType(own), Subterm::InductType(asked)) if own.name == asked.name => (
            context
                .induct_decl(&own.name)
                .expect("a former a term in hand names is in hand")
                .arity()
                .marks(),
            own.params.clone(),
            asked.params.clone(),
        ),
        _ => return Ok(()),
    };

    for (position, (own, asked)) in own.iter().zip(&asked).enumerate() {
        let mark = marks
            .get(position)
            .expect("a former marks each of its parameters");
        match mark {
            Plicity::Witness => named_through_witnesses(context, own, asked, slots, named)?,
            _ => named_through_formers(context, own, asked, slots, named)?,
        }
    }

    Ok(())
}

/// What the dictionary `asked` names of the premises `slots` the dictionary `own` is built from, added to `named`: where both are one witness applied, a premise standing as that witness's own premise is what `asked` gives it there, and a dictionary standing there is read in turn. Where `asked` is a superclass of a witness applied, it is the dictionary that witness holds there ([`superclass_held`]), read in its place: laws over an order ask for the laws of the order's `Eql` at the one the order holds, which a pair's order holds as the pair's `Eql` applied to the orders' own. A premise standing bare is named by unification, and a dictionary that is not the same witness applied names nothing.
fn named_through_witnesses(
    context: &mut Context,
    own: &Term,
    asked: &Term,
    slots: &[MetavarId],
    named: &mut Vec<(MetavarId, Term)>,
) -> Result<(), Error> {
    let own = solved(context, own);
    let mut asked = solved(context, asked);
    while let Subterm::Proj(proj) = &*asked {
        match superclass_held(context, proj)? {
            Some(held) => asked = solved(context, &held),
            None => return Ok(()),
        }
    }
    let (Subterm::Apply(own), Subterm::Apply(asked)) = (&*own, &*asked) else {
        return Ok(());
    };
    let same = match (&*solved(context, &own.head), &*solved(context, &asked.head)) {
        (Subterm::Instance(own), Subterm::Instance(asked)) => own.name == asked.name,
        (own, asked) => own == asked,
    };
    if !same || own.arguments.len() != asked.arguments.len() {
        return Ok(());
    }

    for (own, asked) in own.arguments.iter().zip(&asked.arguments) {
        if own.plicity != Plicity::Witness || asked.plicity != Plicity::Witness {
            continue;
        }
        match &*solved(context, &own.term) {
            Subterm::Metavar(metavar) if slots.contains(&metavar.id) => {
                named.push((metavar.id, asked.term.clone()));
            }
            _ => named_through_witnesses(context, &own.term, &asked.term, slots, named)?,
        }
    }

    Ok(())
}

/// The dictionary the superclass `proj` reads where its record is a witness applied: what that witness's slot holds at those arguments, as resolution filled it where the witness was declared. A record that is no witness applied, or no literal once reduced, holds none.
fn superclass_held(context: &mut Context, proj: &Proj) -> Result<Option<Term>, Error> {
    let record = solved(context, &proj.head);
    if !matches!(&**record.call_root(), Subterm::Instance(_)) {
        return Ok(None);
    }
    let record = reduce_with(context, &record)?;

    Ok(project_literal(&proj.field, record).ok())
}

/// A witness opened for one use of it ([`open_witness`]).
struct OpenedWitness {
    /// The witness, at the instance minted for the use.
    head: Term,
    minted: Universes,
    /// A fresh metavariable for each of its binders, in order.
    args: Vec<(Plicity, Term)>,
    /// Those of its premises, each with the goal it is to answer.
    premises: Vec<(MetavarId, Term, WitnessOrigin)>,
    /// Those of its bounds, each with what it is to prove.
    bounds: Vec<(MetavarId, Term)>,
    /// The concept's application it answers, over those arguments.
    terminal: Term,
}

/// Open `witness` for a use at `extent`: its scheme at a fresh instance, and a fresh metavariable for each of its binders.
fn open_witness(
    context: &mut Context,
    witness: &Witness,
    extent: Option<Extent>,
) -> Result<OpenedWitness, Error> {
    // The witness is instantiated for the term that raised its goal, which is where a bound its scheme states is reported.
    let occurrence = Occurrence {
        instantiated: witness.name,
        extent,
    };
    let (signature, universes) = context.instantiate_universe_bound(
        &witness.universe_context,
        &witness.signature,
        occurrence,
    )?;
    let minted = universes.clone();
    let head = declared(context, witness.name, universes);

    let (args, premises, bounds, terminal) = match &*signature {
        Subterm::FuncType(ft) => {
            let mut args: Vec<(Plicity, Term)> = Vec::with_capacity(ft.plicities().len());
            let mut premises: Vec<(MetavarId, Term, WitnessOrigin)> = Vec::new();
            let mut bounds: Vec<(MetavarId, Term)> = Vec::new();
            let mut positions = SlotPositions::default();
            let mut cursor = ft.telescope.cursor();
            while let Some(Entry {
                mark: plicity,
                hint,
                domain: ty,
                ..
            }) = cursor.entry()
            {
                let position = positions.next(plicity);
                let arg = match witness_parameter(plicity)? {
                    Parameter::Implicit => {
                        let proposition =
                            curios_core::Probe::probed(is_prop(context, &ty))?.unwrap_or(false);
                        let provenance = ArgumentSite {
                            callee: CalleeId::Witness(witness.name),
                            parameter: hint.map(Symbol::new),
                            plicity,
                            position,
                        };
                        let (slot, hole) = context.fresh_metavar(
                            ty.clone(),
                            extent,
                            provenance,
                            proposition,
                            None,
                        );
                        if proposition {
                            bounds.push((slot, ty.clone()));
                        }
                        hole
                    }
                    Parameter::Premise => {
                        let provenance = WitnessOrigin {
                            func: CalleeId::Witness(witness.name),
                            role: Some(WitnessRole::Premise(position)),
                        };
                        let (id, metavar) =
                            context.fresh_witness_metavar(ty.clone(), extent, provenance.clone());
                        premises.push((id, ty.clone(), provenance));
                        metavar
                    }
                };
                cursor.advance(arg.clone());
                args.push((plicity, arg));
            }
            let terminal = cursor.body().expect("a cursor past every entry");
            (args, premises, bounds, terminal)
        }
        _ => (Vec::new(), Vec::new(), Vec::new(), signature),
    };

    Ok(OpenedWitness {
        head,
        minted,
        args,
        premises,
        bounds,
        terminal,
    })
}

/// Instantiate a table hit: fresh metavariables for `@` binders, recursive goals for `use` premises, then unify the result type against the goal (which checks the parameters past the head), a premise the goal's dictionary names taken from it first ([`named_through_formers`]). Premise goals run through the same algorithm; a premise that parks leaves its metavariable in the built term, spliced once it solves.
fn instantiate(
    context: &mut Context,
    witness: &Witness,
    goal: &Term,
    origin: &Lowered,
) -> Result<Resolution, Error> {
    context.kept_where(
        |context| instantiated(context, witness, goal, origin),
        |resolution| matches!(resolution, Resolution::Solved(_)),
    )
}

/// [`instantiate`], with what it solved left in place.
fn instantiated(
    context: &mut Context,
    witness: &Witness,
    goal: &Term,
    origin: &Lowered,
) -> Result<Resolution, Error> {
    let OpenedWitness {
        head,
        minted,
        args,
        premises,
        bounds,
        terminal,
    } = open_witness(context, witness, origin.extent())?;

    // A premise the goal's dictionary names through the witness the head builds its own with is the goal's, before the two are unified: applied to a premise yet to be found, that witness is stuck where the goal's computes, and the unification that names a premise standing bare cannot name this one.
    let slots = premises.iter().map(|(slot, ..)| *slot).collect::<Vec<_>>();
    if !slots.is_empty() {
        let mut named = Vec::new();
        named_through_formers(context, &terminal, goal, &slots, &mut named)?;
        for (slot, dictionary) in named {
            if context.metavar_solution(slot).is_none() {
                context.solve_metavar(slot, dictionary);
            }
        }
    }

    // Instantiated premise types must reflect solutions the terminal unification lands, so unify first, then resolve premises.
    match commit_match(context, &terminal, goal)? {
        Probe::Yes => {}
        Probe::No => {
            return Ok(Resolution::NoMatch);
        }
        Probe::Undecided => {
            return Ok(Resolution::Flex);
        }
    }

    // The witness inhabits *this* goal and no other, so the levels its scheme introduced here that the goal's application names are determined by the goal's — they are not free. Conversion alone does not say so: it equates the two applications' levels, but an equation it cannot turn into an alias — against a level already generalized, or a maximum — stays two constraints. So the instantiation is pinned to what the goal already fixes, *before* the premises: a premise goal is stated in terms of these levels, so pinning first is what makes the same argument hold recursively for every witness the premises pull in. What the goal leaves open belongs to the declaration that raised it, whose finalization settles it with everything else the declaration said — an action read after this witness resolved may still bound a method's level.
    if !minted.is_empty() {
        let terminal = reduce_with(context, &terminal)?;
        // A terminal that is not a concept application pins nothing.
        if let Some((_, from_witness, _)) = as_concept_app(context, &terminal)
            && let Some((_, from_goal, _)) = as_concept_app(context, goal)
            && from_witness.levels.len() == from_goal.levels.len()
        {
            context.pin_universe_instance(&from_witness.levels, &from_goal.levels)?;
        }
    }
    // A premise is part of the answer resolution gives, so it is resolved where it stands: the scheme was taken where nothing named the slot, and what names a premise names the dictionary it belongs to.
    for (id, type_, provenance) in premises {
        // With room to recurse: the search nests as deep as the type it reads, a premise of a premise at each level.
        recurse(|| resolve_witness_goal(context, id, &type_, provenance, origin))?;
    }
    // A bound in the telescope is decided by the parameters the goal just pinned, so it is tried only now; one still waiting on a metavariable is parked like a premise on a flex key.
    for (slot, bound) in bounds {
        let at = BoundAt::Argument;
        if attempt_discharge(context, slot, &bound, at)? {
            context.park(ParkedWork::Discharge { slot, bound, at }, origin.clone());
        }
    }

    let term = match args.is_empty() {
        true => head,
        false => Term::apply_marked(head, args),
    };

    Ok(Resolution::Solved(term))
}

/// Pose a freshly minted witness goal. Where a term awaits its slot, the goal parks for that term: what resolution finds is the slot's own answer, taken where the term has read its parts and nothing solved the slot ([`answer_witness`]), so an argument whose type holds a dictionary names it whichever of the two the walk reaches first. Where no term awaits the slot, the goal is resolved where it stands ([`resolve_witness_goal`]). It is posed here only for a slot a later part of its term can name: one nothing can has resolution as its one source, and is asked of it ([`ask_witness_goal`]). A slot unification has already solved is left as it stands.
pub fn attempt_witness_goal(
    context: &mut Context,
    slot: MetavarId,
    goal: &Term,
    provenance: WitnessOrigin,
    origin: &Lowered,
) -> Result<(), Error> {
    if context.metavar_solution(slot).is_some() {
        return Ok(());
    }
    if context.awaits_any(&Term::hole(slot)) {
        context.park(
            ParkedWork::Witness {
                slot,
                goal: goal.clone(),
                provenance,
                ahead: false,
            },
            origin.clone(),
        );
        return Ok(());
    }

    resolve_witness_goal(context, slot, goal, provenance, origin)
}

/// Ask a freshly minted witness goal whose slot nothing later can name. Resolution is the one source the slot has, so the goal is resolved where it stands ([`resolve_witness_goal`]), but where its type holds, beneath the heads it is keyed by, what a standing term has yet to settle: what answers it would give that, and a part of the term still to be read may say it. Such a goal parks for the term, which asks it once its parts are read and ahead of every choice it takes ([`Context::complete`]).
///
/// **What a part says outright comes first, then the nearest premise that agrees with it and gives no waiting literal a type it cannot be, or the table, then what is chosen for want of either.** `told(ns)` under a premise at `List(A)` runs at what `ns` holds, whichever stands first in `told`'s telescope. A lambda's body, a match's arms, two calls that agree and a number's default come after the answer, as they do where the goal is resolved where it stands. A goal open at a head has nothing to be keyed by and waits for its turn.
pub fn ask_witness_goal(
    context: &mut Context,
    slot: MetavarId,
    goal: &Term,
    provenance: WitnessOrigin,
    origin: &Lowered,
) -> Result<(), Error> {
    if open_beneath_its_heads(context, goal)? {
        context.park(
            ParkedWork::Witness {
                slot,
                goal: goal.clone(),
                provenance,
                ahead: true,
            },
            origin.clone(),
        );
        return Ok(());
    }

    resolve_witness_goal(context, slot, goal, provenance, origin)
}

/// Resolve a freshly minted witness goal where it stands: solved, or parked on a flex key. It is what a slot asks that nothing after it can say more of — a call's whose binder no later parameter's type and no result type mentions, at a type its call leaves nothing open in, an operator's, a scheme's premise — since resolution is the one source such a slot has, and what a dictionary's superclass field asks, whatever term awaits it: a superclass is the table's entry at its key, and no other field's type names another (`documentation/design/surface/concepts-resolve-with-global-coherence.md`), so the goal waits for nothing the literal has yet to read. A definite failure is an error at `origin`'s extent, and a key a witness that has not elaborated is spelled at is [`Error::Unfinished`], which voids the attempt. A slot unification has already solved is left as it stands.
pub fn resolve_witness_goal(
    context: &mut Context,
    slot: MetavarId,
    goal: &Term,
    provenance: WitnessOrigin,
    origin: &Lowered,
) -> Result<(), Error> {
    resolve_witness_goal_or(
        context,
        slot,
        goal,
        provenance,
        origin,
        |context, provenance| no_witness_error(context, goal, provenance, origin.extent().as_ref()),
    )
}

/// [`resolve_witness_goal`] for a form that states its own refusal: a definite miss where the goal stands is the error `missing` makes, at `origin`'s extent, rather than the missing witness. A goal that parks and misses later is reported as a parked goal is.
pub fn resolve_witness_goal_or(
    context: &mut Context,
    slot: MetavarId,
    goal: &Term,
    provenance: WitnessOrigin,
    origin: &Lowered,
    missing: impl FnOnce(&mut Context, &WitnessOrigin) -> Error,
) -> Result<(), Error> {
    if context.metavar_solution(slot).is_some() {
        return Ok(());
    }

    match resolve_witness(context, goal, Some(&provenance), origin)? {
        Resolution::Solved(term) => {
            context.solve_metavar(slot, term);
            Ok(())
        }
        Resolution::Flex => {
            context.park(
                ParkedWork::Witness {
                    slot,
                    goal: goal.clone(),
                    provenance,
                    ahead: false,
                },
                origin.clone(),
            );
            Ok(())
        }
        Resolution::Poisoned => Err(Error::Poisoned),
        Resolution::NoMatch => Err(missing(context, &provenance).at_opt(origin.extent())),
    }
}

/// Retry a parked witness goal, from `retry_parked`'s wake path. A wake resolves nothing: a goal whose slot was solved while it waited, by the unification that named a dictionary for it, is dropped, and any other waits on, for the completion of the term that awaits its slot or for the item's drain ([`answer_witness`]). Resolved here, a key an earlier argument gave would take the registered witness before a later argument's type could name another.
pub fn retry_witness(
    context: &mut Context,
    slot: MetavarId,
    goal: Term,
    provenance: WitnessOrigin,
    ahead: bool,
    origin: Lowered,
    frames: HeldFrames,
) {
    if context.metavar_solution(slot).is_some() {
        return;
    }

    context.repark(
        ParkedWork::Witness {
            slot,
            goal,
            provenance,
            ahead,
        },
        origin,
        frames,
    );
}

/// Answer a parked witness goal standing on the frames it holds, where the term that awaited its slot completes or the item drains: the witness resolution finds solves the slot, a key still flex leaves the goal parked, and a definite miss is the error [`attempt_witness_goal`] raises. A goal whose slot was solved while it waited is dropped.
pub fn answer_witness(
    context: &mut Context,
    slot: MetavarId,
    goal: Term,
    provenance: WitnessOrigin,
    origin: Lowered,
    frames: HeldFrames,
) -> Result<(), Error> {
    if context.metavar_solution(slot).is_some() {
        return Ok(());
    }

    let (resolution, guess) = context.standing_on(&frames, |context| {
        let resolution = resolve_witness(context, &goal, Some(&provenance), &origin)?;
        // Undecided or past the budget, the question tells nothing and the refusal stands as it is.
        let guess = match resolution {
            Resolution::NoMatch => {
                curios_core::Probe::probed(guess_refused(context, slot, &goal))?.flatten()
            }
            _ => None,
        };

        Ok::<_, Error>((resolution, guess))
    })?;

    match resolution {
        Resolution::Solved(term) => {
            context.solve_metavar(slot, term);
            Ok(())
        }
        Resolution::Flex => {
            context.repark(
                ParkedWork::Witness {
                    slot,
                    goal,
                    provenance,
                    ahead: false,
                },
                origin,
                frames,
            );
            Ok(())
        }
        Resolution::Poisoned => Err(Error::Poisoned),
        Resolution::NoMatch => {
            // The name is looked for where the refusal is met, past the statement whose goal it is.
            let guess = guess.map(|guess| guess.beside(context, &goal));

            Err(
                no_witness_at_guess(context, &goal, &provenance, guess, origin.extent().as_ref())
                    .at_opt(origin.extent()),
            )
        }
    }
}

/// An embedding a goal waits for with something of its source open, `Monad/Lift(?N, M)`: what the item's drain names the source of, once nothing else is left to.
///
/// **An action that names no monad is one of the monad it is embedded into**, as it is one of its region's under a `!`. A source that names some of its monad, `Over(?M, E)` into `Over(Io, E)` for a transformer `Over`, is given the rest of it so, and one that names another is none.
pub struct OpenEmbedding {
    /// The goal, its two monads reduced and what is solved of them spelled.
    goal: Term,
    /// The target's embedding in itself, `Monad/Lift(M, M)`.
    itself: Term,
    /// What is open of the goal, its source's among it: what naming the source may settle.
    settles: BTreeSet<MetavarId>,
}

impl OpenEmbedding {
    /// The embedding `goal` waits for, where it is one and something of its source is open.
    pub fn of(context: &mut Context, goal: &Term) -> Result<Option<Self>, Error> {
        let goal = reduce_with(context, goal)?;
        let Some((concept, universes, params)) = as_concept_app(context, &goal) else {
            return Ok(None);
        };
        if concept != Global::Authored(context.syntax().lift.lift.concept.authored()) {
            return Ok(None);
        }
        let monads = params
            .iter()
            .map(|monad| {
                let reduced = reduce_with(context, monad)?;
                Ok(zonk_solved_term_metas(context, &reduced))
            })
            .collect::<Result<Vec<_>, Error>>()?;
        let [source, target] = monads.as_slice() else {
            return Ok(None);
        };
        if !source.has_metavar() {
            return Ok(None);
        }
        let itself = vec![target.clone(), target.clone()];
        let goal = Term::struct_type_at(concept, universes.clone(), monads);

        Ok(Some(Self {
            itself: Term::struct_type_at(concept, universes, itself),
            settles: goal.metavars(),
            goal,
        }))
    }

    /// Whether `other` is another embedding, and something this one may settle is open in it as well: the one named first would then decide what the other is, so neither is. Two alike up to their levels are one, and naming either names both.
    pub fn contends(&self, other: &Self) -> bool {
        !self.settles.is_disjoint(&other.settles)
            && self
                .goal
                .level_differences(&other.goal, |_| false, &())
                .is_none()
    }

    /// Whether a check still to be read may name something this embedding would settle: something it `uses`, open in the type of a local its term names, where it waits for nothing else of this embedding's. One that `waits` for this very embedding is read only once it is named, so it says nothing of it first.
    pub fn may_be_named_by(&self, waits: &BTreeSet<MetavarId>, uses: &BTreeSet<MetavarId>) -> bool {
        !self.settles.is_disjoint(uses) && self.settles.is_disjoint(waits)
    }

    /// Hold the embedding to its target's in itself, and answer whether it is one. Only where that one resolves: a monad that declares none, as `State` does, leaves the source unnamed, and the goal is reported as the argument nothing gave.
    pub fn name_source(&self, context: &mut Context, origin: &Lowered) -> Result<bool, Error> {
        Ok(resolves(context, &self.itself, origin)?
            && matches!(commit_match(context, &self.itself, &self.goal)?, Probe::Yes))
    }
}

/// What a witness declaration's type says: its telescope with every binder opened, the concept it witnesses with that application's parameters, and the key it registers under — the tuple of rigid heads of those parameters.
struct WitnessSignature {
    /// Each binder as what it is to the witness ([`witness_parameter`]), opened free variable and declared type, in written order.
    pub binders: Vec<(Parameter, Free, Term)>,
    pub concept: Global,
    /// The concept application it is declared at, under the opened binders.
    pub terminal: Term,
    /// The concept application's parameters, under the opened binders.
    pub params: Vec<Term>,
    pub key: WitnessKey,
}

/// The arguments a key reads of an application of `concept` to `args`, each beside its position: every one but a dictionary the concept takes, which has no head. Whatever reads a key, or weighs an application by one, reads these alone.
fn keyed<'a>(context: &Context, concept: &Global, args: &'a [Term]) -> Vec<(usize, &'a Term)> {
    let marks = context
        .struct_decl(concept)
        .expect("a concept applied names a declaration in hand")
        .arity
        .marks();

    args.iter()
        .enumerate()
        .filter(|(position, _)| {
            marks
                .get(*position)
                .expect("a concept marks each of its parameters")
                != &Plicity::Witness
        })
        .collect()
}

/// What a parameter is to its witness: an `@` one, which unifying the witness's head with a goal solves, or a premise, a `use` one, resolved in its turn once the head is met.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Parameter {
    Implicit,
    Premise,
}

/// What a witness's parameter of mark `mark` is. A witness is found by its key and never applied by a program, so a plain parameter has no argument to take and is refused. Read where a witness is registered and where a registered one is instantiated, so neither walk holds what the other decided of a mark.
fn witness_parameter(mark: Plicity) -> Result<Parameter, Error> {
    match mark {
        Plicity::Implicit => Ok(Parameter::Implicit),
        Plicity::Witness => Ok(Parameter::Premise),
        Plicity::Explicit => Err(Error::ExplicitWitnessParam),
    }
}

/// Read `signature` as a witness declaration's type; see [`WitnessSignature`]. What a key *is* is defined here and nowhere else, which is what lets a second caller holding a witness's signature answer the question without restating the answer — `recovery::withhold`, which poisons the key of a witness its item never got to register.
///
/// `signature` is *elaborated*, and must be: reduction leaves a lowered concept application as the `Apply` it was written as, since a concept's name is rigid and unfolds to no `StructType` — building the node the heads are read off is elaboration's, not reduction's. Every refusal below is one `register_witness` raises, and a caller that only wants the key discards them.
fn read_witness_signature(
    context: &mut Context,
    signature: &Term,
) -> Result<WitnessSignature, Error> {
    let reduced = reduce_with(context, signature)?;

    // Peel the telescope, opening each binder with its own label as a neutral free variable (elaborated binder labels are entropy-fresh, so they cannot collide).
    let mut binders: Vec<(Parameter, Free, Term)> = Vec::new();
    let terminal = match &*reduced {
        Subterm::FuncType(ft) => {
            let mut cursor = ft.telescope.cursor();
            while let Some(Entry {
                mark: plicity,
                domain: ty,
                ..
            }) = cursor.entry()
            {
                let parameter = witness_parameter(plicity)?;
                let binder = cursor.advance_fresh(|hint| context.fresh(hint));
                binders.push((parameter, binder, ty));
            }
            cursor.body().expect("a cursor past every entry")
        }
        _ => reduced.clone(),
    };

    let terminal = reduce_with(context, &terminal)?;
    let Subterm::StructType(StructType {
        name: concept_name,
        params,
        ..
    }) = &*terminal
    else {
        return Err(Error::witness_not_a_concept(terminal.clone()));
    };
    if context.concept(concept_name).is_none() {
        return Err(Error::witness_not_a_concept(terminal.clone()));
    }

    // Key on every parameter but a dictionary the concept takes, which has no head: each must reduce to a rigid, keyable head. A concept of no parameter, or of dictionaries alone, has no head to key on at all — it is supplied through a local `use` binder, never the global table.
    let read = keyed(context, concept_name, params);
    if read.is_empty() {
        return Err(Error::parameterless_witness_concept(*concept_name));
    }
    let mut heads = Vec::with_capacity(read.len());
    for (position, param) in read {
        let head = reduce_with(context, param)?;
        // A function's body names whatever global heads its application, and reduction does not read a definition through under a binder: a nominal key is one only where it names a declared type, which is the key every goal at it reaches.
        let Some(head) = HeadKey::spelled_beneath(&head).filter(|key| match key {
            HeadKey::Nominal(name) => {
                context.induct_decl(name).is_some() || context.struct_decl(name).is_some()
            }
            _ => true,
        }) else {
            return Err(Error::invalid_witness_head(position, head));
        };
        heads.push(head);
    }

    Ok(WitnessSignature {
        binders,
        concept: *concept_name,
        terminal: terminal.clone(),
        params: params.clone(),
        key: WitnessKey::from(heads),
    })
}

/// Whether the orphan rule takes a witness of `concept` at `heads` declared in `module`: where the unit `module` is of declares the concept, or a head of the key.
fn may_declare(context: &Context, module: &Qualifier, concept: &Global, heads: &[HeadKey]) -> bool {
    let declaring = context.mount_of_module(module);
    let owns = |other: Option<&Mount>| match (declaring, other) {
        (Some(here), Some(there)) => here.prefix == there.prefix,
        _ => false,
    };

    owns(context.mount_of(concept)) || heads.iter().any(|head| owns(context.mount_of_head(head)))
}

/// Whether the witness of `concept` that `key` misses was refused, or may be one the parser could not read: what misses it is that refusal's dependent, and says nothing.
pub fn withheld_at(context: &Context, concept: &Global, key: &WitnessKey) -> bool {
    context.is_poisoned_witness(concept, key) || may_be_lost(context, concept, key.heads())
}

/// Whether the witness that would answer `goal` is withheld ([`withheld_at`]), a parameter still open at a hole, itself or beneath its binders, keyed by the head `given` holds for that hole. `false` where a parameter has neither.
pub fn answer_withheld(
    context: &mut Context,
    goal: &Term,
    given: &BTreeMap<MetavarId, HeadKey>,
) -> Result<bool, Error> {
    let goal = reduce_with(context, goal)?;
    let Some((concept, _, params)) = as_concept_app(context, &goal) else {
        return Ok(false);
    };
    let mut heads = Vec::with_capacity(params.len());
    for (_, param) in keyed(context, &concept, &params) {
        let param = reduce_with(context, param)?;
        let head = match key_beneath(context, &param)? {
            KeyedBy::Head(head) => Some(head),
            KeyedBy::Open(Some(hole)) => given.get(&hole).cloned(),
            KeyedBy::Open(None) | KeyedBy::Variable(_) | KeyedBy::Nothing => None,
        };
        let Some(head) = head else {
            return Ok(false);
        };
        heads.push(head);
    }

    Ok(!heads.is_empty() && withheld_at(context, &concept, &WitnessKey::from(heads)))
}

/// Whether a witness of `concept` at `heads`, which none stands at, may be one the parser could not read: a module of the unit holds an item that may have been a witness, and may declare this one. What misses it is that item's dependent, as what misses a refused witness is the refusal's.
pub fn may_be_lost(context: &Context, concept: &Global, heads: &[HeadKey]) -> bool {
    context
        .lost_witnesses()
        .iter()
        .any(|module| may_declare(context, module, concept, heads))
}

/// Register an elaborated definition as a witness: validate its telescope (no explicit binders, regular premises), key it on the tuple of rigid heads of the concept's parameters, and insert it into the program-wide table — rejecting a duplicate key. `signature` is the definition's *elaborated* type, and `module` its declaring `Definition`'s own island, which the orphan-rule check below resolves to a mount. Registration ignores `pub`: visibility governs the name, never table membership.
pub fn register_witness(
    context: &mut Context,
    name: &Global,
    signature: &Term,
    universe_context: UniverseContext,
    module: &Qualifier,
) -> Result<(), Error> {
    let WitnessSignature {
        binders,
        concept: concept_name,
        terminal,
        params,
        key,
    } = read_witness_signature(context, signature)?;

    // A witness the unit declares answers questions under the key its signature is spelled at before it elaborates, so the key it registers under is that one or it is refused: a goal resolved against the spelling would otherwise wait on a witness that registers somewhere else.
    let spelled = context
        .spelled_witness(name)
        .map(|spelled| spelled.copied());
    if let Some(spelled) = spelled
        && spelled != Some((concept_name, key))
    {
        return Err(Error::witness_key_not_spelled(
            concept_name,
            key,
            spelled.map(|(_, spelled)| spelled),
        ));
    }

    // Each side is weighed as it reduces at every part, a goal being met as it reduces, and by the bound that holds however the parameters are filled: the head by the least it comes to, a premise by the most.
    // Termination (Paterson's conditions): every `use` premise is strictly smaller than the concept application it serves — its variables are this witness's own binders, none of them occurs more often than in the head, and it has fewer nodes in all — so resolution through it is structurally decreasing, with no fuel or tabling. A premise may name a constant beside a binder, `Lift(Io, M)` under a head `Lift(Io, (A) => Over(M, E, A))`, which a variables-only rule would refuse for nothing: the constant weighs one node and decreases like any other. A dictionary is weighed on neither side: a goal is looked up by its key, so one that grows there goes on growing however large a dictionary its head holds, and one that shrinks there ends however large a dictionary its premise does.
    let binder_names: BTreeSet<&Free> = binders.iter().map(|(_, n, _)| n).collect();
    let head = reduced_keyed(context, &concept_name, &params)?;
    context.hold_askable(*name, askable(context, &concept_name, &params, &head));
    let (head_size, head_occurrences) = measure(&head, &binder_names, Side::Head);
    for (parameter, _, type_) in &binders {
        if !matches!(parameter, Parameter::Premise) {
            continue;
        }
        let premise = reduce_with(context, type_)?;
        let Subterm::StructType(StructType {
            name: premise_concept,
            params: premise_args,
            ..
        }) = &*premise
        else {
            return Err(Error::non_regular_witness_premise(premise.clone()));
        };
        if context.concept(premise_concept).is_none() {
            return Err(Error::non_regular_witness_premise(premise.clone()));
        }
        let bound = premise_args.iter().all(|arg| {
            arg.mentions()
                .locals()
                .all(|free| binder_names.contains(free))
        });
        let weighed = reduced_keyed(context, premise_concept, premise_args)?;
        if weighed
            .iter()
            .any(|(_, arg)| stands_over(arg, &binder_names))
        {
            return Err(Error::unweighed_witness_premise(premise.clone()));
        }
        let (premise_size, premise_occurrences) = measure(&weighed, &binder_names, Side::Premise);
        let decreasing = premise_size < head_size
            && premise_occurrences.iter().all(|(free, count)| {
                head_occurrences
                    .get(free)
                    .is_some_and(|in_head| count <= in_head)
            });
        if !(bound && decreasing) {
            return Err(Error::non_regular_witness_premise(premise.clone()));
        }
    }

    // The orphan rule: a witness may be declared only where the concept it witnesses, or at least one rigid type in its key, is already declared — never by a third root unrelated to both. Without this, two unrelated roots could each legally `satisfy` the same `(concept, key)` pair, a collision that is unfixable once both are linked into one program (see `documentation/design/surface/concepts-resolve-with-global-coherence.md`). Checked before the duplicate-key insert below: "not allowed to register this at all" is the more fundamental violation than "and it also collides."
    //
    // **No root is exempt.** Exempting `/std`, on the grounds that it and `/sys` are one coordinated standard library rather than independent packages, would decide nothing: every concept `/std` witnesses is `/std`'s own, so clause one admits every one of its witnesses on its own terms, including the tuple-keyed ones and the ones keyed on a `/sys`-homed carrier whose head owns nothing. An exemption that decides nothing is a rule nobody can check.
    //
    // Ownership is compared by *mount prefix*, which is what makes the rule bite between two ordinary units at all: two packages are two mounts, which is exactly where two independent authors could collide.
    //
    // A declaration owned by no mount matches nothing, including another unowned one: `owns` answers `false` unless both sides name a mount. That is the conservative direction — such a witness can only be refused, never admitted by an accidental `None == None`.
    if !may_declare(context, module, &concept_name, key.heads()) {
        return Err(Error::orphan_witness(concept_name, key, *module));
    }

    let witness = Witness {
        name: *name,
        module: *module,
        universe_context,
        signature: signature.clone(),
    };
    if let Some(parameter) = left_open(context, &witness, &binders, &terminal)? {
        return Err(Error::witness_parameter_left_open(
            Term::free_var(&parameter),
            terminal,
        ));
    }

    if let Some(first) = context.insert_witness(concept_name, key, witness) {
        return Err(Error::duplicate_witness(concept_name, key, first, *module));
    }

    Ok(())
}

/// The `@` parameter of `witness` that its head leaves open where it is held to its own spelling, `itself` over `binders` as variables, as [`instantiate`] holds it to a goal. That comparison decides and chooses nothing, so a parameter it finds no answer for there, where the goal spells each part the head does, it finds none for at any goal. A premise is resolved and a bound is proved once the rest are known, so neither is one.
fn left_open(
    context: &mut Context,
    witness: &Witness,
    binders: &[(Parameter, Free, Term)],
    itself: &Term,
) -> Result<Option<Free>, Error> {
    context.retracting(|context| {
        context.with_frame(|context| {
            for (_, binder, type_) in binders {
                context.assume(binder, type_);
            }
            let OpenedWitness {
                args,
                bounds,
                terminal,
                ..
            } = open_witness(context, witness, None)?;
            convert_outcome(context, &Term::type_ground(), &terminal, itself).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::convert_exhausted(terminal.clone(), itself.clone(), refusal)
                })
            })?;

            Ok(binders
                .iter()
                .zip(&args)
                .find_map(|((parameter, binder, _), (_, argument))| {
                    let Subterm::Metavar(hole) = &**argument else {
                        return None;
                    };
                    let asked = *parameter == Parameter::Implicit
                        && bounds.iter().all(|(bound, ..)| *bound != hole.id);

                    (asked && context.metavar_solution(hole.id).is_none()).then_some(*binder)
                }))
        })
    })
}

/// Which side of a witness is weighed ([`measure`]). The search ends where every premise is smaller than its head however the witness's parameters are filled, so the two are held to opposite bounds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Side {
    /// The head, weighed by the least it comes to: a form left standing over a parameter ([`stands`]) and a number's successor over one count one node and none of the parameters they name, since the one reduces to anything where the parameter is filled and the other is one node where it is a literal.
    Head,
    /// A premise, weighed by the most it comes to: a successor as it is written, which never grows, and no form left standing over a parameter, which `register_witness` refuses first ([`stands_over`]).
    Premise,
}

/// The arguments a key reads of `concept` applied to `args` ([`keyed`]), each beside its position and reduced at every part ([`normalize_whole`]): a goal is met as it reduces, so a definition weighs what it comes to, whatever it is written as.
fn reduced_keyed(
    context: &mut Context,
    concept: &Global,
    args: &[Term],
) -> Result<Vec<(usize, Term)>, Error> {
    let read = keyed(context, concept, args)
        .into_iter()
        .map(|(position, arg)| (position, arg.clone()))
        .collect::<Vec<_>>();

    read.into_iter()
        .map(|(position, arg)| {
            let whole = normalize_whole(context, arg.clone()).map_err(|error| {
                Error::from_reduce(error, |refusal| Error::reduce_exhausted(arg, refusal))
            })?;

            Ok((position, whole))
        })
        .collect()
}

/// What a reader must see to ask for the witness of `concept` at `params`, in each of the two ways it may be written ([`Exposed::askable`](crate::Exposed::askable)): the declarations the arguments its key reads reach as they are written, and the types declared among `head`, the same arguments reduced at every part ([`reduced_keyed`]).
///
/// Of the first what they reach and not what they mention, since a type applied in full is a node, which no reference records. Of the second the types alone, since a value a reader cannot write may be handed to it by a function.
fn askable(
    context: &Context,
    concept: &Global,
    params: &[Term],
    head: &[(usize, Term)],
) -> [Vec<Global>; 2] {
    let mut written = BTreeSet::new();
    for (_, param) in keyed(context, concept, params) {
        written.extend(param.reaches());
    }
    let mut types = BTreeSet::new();
    let mut pending = head.iter().map(|(_, arg)| arg.clone()).collect::<Vec<_>>();
    while let Some(part) = pending.pop() {
        match &*part {
            Subterm::InductType(family) => {
                types.insert(family.name);
            }
            Subterm::StructType(structure) => {
                types.insert(structure.name);
            }
            _ => {}
        }
        Bound::any_term(&*part, &mut |child: &Term| {
            pending.push(child.clone());
            false
        });
    }

    [written, types].map(|names| names.into_iter().collect())
}

/// Whether `node`, of a term reduced at every part, is a form left standing: an application, a match, a field read, a block, a recursion, or an operation of `/sys` over operands. A type `/sys` forms over another, a list and a number are a value's own shape, and are parts.
fn stands(node: &Term) -> bool {
    match &**node {
        Subterm::Apply(_) | Subterm::Match(_) | Subterm::Proj(_) | Subterm::Let(_) => true,
        Subterm::Intrinsic(
            Intrinsic::ListType(_)
            | Intrinsic::BoxType(_)
            | Intrinsic::IoType(_)
            | Intrinsic::List { .. }
            | Intrinsic::Nat(_),
        ) => false,
        Subterm::Intrinsic(operation) => !operation.operands().is_empty(),
        _ => false,
    }
}

/// Whether `node` names one of `binders`.
fn names_any(node: &Term, binders: &BTreeSet<&Free>) -> bool {
    node.mentions().locals().any(|free| binders.contains(free))
}

/// Whether `term`, reduced at every part, holds a form left standing ([`stands`]) that names one of `binders`: what it comes to is whatever the binder makes it, so no size read off it bounds the goal it becomes.
fn stands_over(term: &Term, binders: &BTreeSet<&Free>) -> bool {
    term.try_walk(
        &mut (),
        |_, node| match stands(node) && names_any(node, binders) {
            true => ControlFlow::Break(()),
            false => ControlFlow::Continue(Enter::Descend),
        },
        |_, _, _| (),
    )
    .is_break()
}

/// Paterson's measure of the arguments a key reads ([`keyed`]), reduced ([`reduced_keyed`]) and weighed as `side` is: their node count and how often each of the witness's own binders occurs in them, counted per path rather than per shared node so a subterm used twice weighs twice — the size a witness head must strictly exceed each of its premises in.
fn measure(
    args: &[(usize, Term)],
    binders: &BTreeSet<&Free>,
    side: Side,
) -> (usize, BTreeMap<Free, usize>) {
    let mut size = 0;
    let mut occurrences = BTreeMap::new();

    for (_, arg) in args {
        let (arg_size, arg_occurrences) = arg.walk(
            &mut (),
            |_, node| {
                // In the head, what a parameter can make smaller is counted as the least it comes to: one node, and none of the parameters it names.
                let least = side == Side::Head
                    && (stands(node) || matches!(&**node, Subterm::Intrinsic(Intrinsic::Nat(_))))
                    && names_any(node, binders);
                match least {
                    true => Enter::Skip((1, BTreeMap::new())),
                    false => Enter::Descend,
                }
            },
            |_, term, children| {
                let mut size = 1;
                let mut occurrences = BTreeMap::new();

                for (child_size, child_occurrences) in children {
                    size += child_size;

                    for (free, count) in child_occurrences {
                        *occurrences.entry(free).or_insert(0) += count;
                    }
                }

                if let Subterm::Var(var) = &**term
                    && let Some(free) = var.as_free()
                    && binders.contains(free)
                {
                    *occurrences.entry(*free).or_insert(0) += 1;
                }

                (size, occurrences)
            },
        );

        size += arg_size;

        for (free, count) in arg_occurrences {
            *occurrences.entry(free).or_insert(0) += count;
        }
    }

    (size, occurrences)
}

/// What each superclass edge of the concept `name` reaches: the concept its `use` field's type reduces to an application of. Read under the frame the fields were checked in, since an edge's type may name the concept's parameters.
///
/// Where an edge stands is its field's mark; this is the other half, and it is read off the elaborated type rather than the written head, so an alias of a concept application is an edge, as it is a premise.
pub fn superclass_targets(
    context: &mut Context,
    name: &Global,
    edges: &[Term],
) -> Result<Vec<Global>, Error> {
    edges
        .iter()
        .map(|edge| {
            let reduced = reduce_with(context, edge)?;
            // A concept of the item being declared is its item's binder there, which the edge applies.
            let reached = match &*reduced {
                Subterm::StructType(reached) => Some(reached.name),
                _ => member_applied(context.group_members(), &reduced).map(|(name, _)| *name),
            };
            match reached {
                Some(reached) if context.concept(&reached).is_some() => Ok(reached),
                _ => Err(
                    // The solution the edge's dispatch was given is written in, so the reader names its operator.
                    Error::unknown_superclass(*name, zonk_solved_term_metas(context, edge))
                        .at_opt(edge.extent()),
                ),
            }
        })
        .collect()
}

/// The premise that answers the superclass edge `edge` of a concept, itself or through a superclass of its own, among `premises`, the dictionaries the concept takes, each by its binder with its type: what the edge would hold a second copy of.
///
/// The search is a goal's among the premises in scope ([`resolve_witness`]), over these alone. A comparison that waits answers nothing, as it resolves nothing.
pub fn premise_answering<'a>(
    context: &mut Context,
    premises: &'a [(Free, Term)],
    edge: &Term,
) -> Result<Option<&'a Term>, Error> {
    premise_where(context, premises, |context, type_| {
        Ok(matches!(probe_match(context, type_, edge)?, Probe::Yes))
    })
}

/// The first of `premises`, each a dictionary by its binder with its type, whose type `holds` of, or the type of a superclass of its own, by depth.
fn premise_where<'a>(
    context: &mut Context,
    premises: &'a [(Free, Term)],
    mut holds: impl FnMut(&mut Context, &Term) -> Result<bool, Error>,
) -> Result<Option<&'a Term>, Error> {
    let mut frontier = premises
        .iter()
        .enumerate()
        .map(|(premise, (binder, type_))| Reached {
            term: Term::free_var(binder),
            type_: type_.clone(),
            premise,
        })
        .collect::<Vec<_>>();
    while !frontier.is_empty() {
        let mut next = Vec::new();
        for node in &frontier {
            if holds(context, &node.type_)? {
                let (_, type_) = &premises[node.premise];
                return Ok(Some(type_));
            }
            next.extend(superclass_projections(context, node)?);
        }
        frontier = next;
    }

    Ok(None)
}

/// Record what the superclass edges of the concept `name` reach, and hold the superclass graph to its rule with them in it.
pub fn record_superclasses(
    context: &mut Context,
    name: &Global,
    supers: Vec<Global>,
) -> Result<(), Error> {
    if context.concept(name).is_none() {
        return Ok(());
    }
    context.update_concept(name, ConceptDecl { supers });

    check_concept_registry(context)
}

/// Validate the concept registry as it stands: every superclass edge recorded reaches a registered concept, and the graph they form is acyclic. A concept whose fields are not elaborated yet has no edge recorded, and is held when its own are ([`record_superclasses`]) — so a cycle is refused where its last edge arrives.
pub fn check_concept_registry(context: &Context) -> Result<(), Error> {
    let concepts = context.concepts();

    // A superclass is the unit's own or a unit's in scope, so each edge is followed through the registry as the context holds it, the scope beneath the unit's own table, and by the lookup that notes no question and waits on no declaration's elaboration: validating the registry is no declaration's need of another, and a concept a recompile keeps is published before it is read (`Context::registered_concept`).
    for (name, concept) in concepts {
        for target in &concept.supers {
            if context.registered_concept(target).is_none() {
                return Err(Error::unknown_superclass(
                    *name,
                    Term::instance(*target, Universes::default()),
                ));
            }
        }
    }

    // Three-color DFS over the superclass edges, from the unit's own concepts. A direct self-edge is just the shortest cycle: it revisits its own name while `visiting` still holds it, so no separate check precedes the walk. Every target was proven present above, and a concept of a unit in scope had its own proven where that unit was compiled, which is what lets the lookup expect.
    fn visit(
        context: &Context,
        name: &Global,
        visiting: &mut BTreeSet<Global>,
        done: &mut BTreeSet<Global>,
    ) -> Result<(), Error> {
        if done.contains(name) {
            return Ok(());
        }
        if !visiting.insert(*name) {
            return Err(Error::cyclic_superclass(*name));
        }
        let concept = context
            .registered_concept(name)
            .expect("every superclass target is a registered concept");
        for target in &concept.supers {
            visit(context, target, visiting, done)?;
        }
        visiting.remove(name);
        done.insert(*name);
        Ok(())
    }

    let mut visiting = BTreeSet::new();
    let mut done = BTreeSet::new();
    for name in concepts.keys() {
        visit(context, name, &mut visiting, &mut done)?;
    }

    Ok(())
}
