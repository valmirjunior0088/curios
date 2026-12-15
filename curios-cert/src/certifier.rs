//! The independent certifier: the judgments that decide whether a term is well-typed, written against the representation and nothing else.
//!
//! The elaborator in `curios-elab` is a large, stateful program. It inserts implicit arguments, invents and solves metavariables, parks and wakes conversion goals, resolves witnesses, refines scrutinees inside match arms, and memoizes almost all of it. Every one of those mechanisms exists to make *Curios* ergonomic, and every one of them is a way for a bad program to be admitted. What this module provides is the other half of the bargain: a second opinion that shares none of that machinery.
//!
//! The independence is structural, not a matter of discipline. This crate does not depend on `curios-elab`, so nothing here can consult a metavariable store, a refinement, or a cached elaboration — not because the code declines to, but because those types are not in scope. A judgment the elaborator gets wrong is re-decided here from the term alone.
//!
//! What the certifier *does* share is the representation: [`Term`], its binder discipline, the intrinsic roster, and the intrinsic folds. Sharing a representation is not sharing a judgment. Two checkers that disagree about a term's type while agreeing on what a term *is* still catch each other's mistakes; two that share the rule that admits a bad program catch nothing. That line is why [`Reducer`] exists, and it is why the match dispatch in `whnf` is written out again here rather than lifted from the elaborator's reducer, which it closely resembles.
//!
//! # Refusing beats guessing
//!
//! Where the elaborator cannot classify something it falls back conservatively and carries on, because a diagnostic is worth more to a programmer than a refusal. The certifier does the opposite: a shape it cannot classify is an [`Error`], not a default. A guessed universe level is the unsound direction — it claims a type is smaller than it is — and a checker that guesses is not a second opinion. The cost is that the certifier may reject a term the elaborator accepted; that is a disagreement to investigate, which is exactly what a second opinion is for.

mod at;
pub use at::*;

mod by_value;
pub use by_value::{
    ByValue, as_sort, bears_proof, binds_a_value, carries_information, convert, erased_half,
    local_head, looked_up, sort_of_intrinsic, synth_neutral,
};

mod convert;
pub use convert::{asked_classes, asked_within, proof_parts, stated_payload, unread_payload};

mod globals;
use globals::*;
pub use globals::{Globals, Held, Unvisited, held, induct_alike, struct_alike};

mod infer;
use infer::*;
pub use infer::{Arm, check, enter, infer};

mod memos;
use memos::*;

mod module;
pub use module::*;

mod positions;
pub use positions::ItemPositions;
use positions::*;

mod calls;
use calls::*;

mod reads;
use reads::*;

mod reader;
pub use reader::*;

mod scope;
use scope::*;

mod sort;
use sort::*;
pub use sort::{Sort, declared_into_prop};

mod spend;
use spend::*;

mod stating;
pub use stating::*;

mod whnf;
pub use whnf::*;

mod witness;
use witness::*;

#[cfg(any(test, feature = "test-support"))]
mod test_support;

use {
    crate::Filed,
    curios_analysis::{
        Classification, DeclaredPart, Driver, Erased, FromNoValue, Judge, MemberLabel, Obtaining,
        entails, local_root, retyped,
    },
    curios_common::{Plicity, SyntaxRegistry, variants},
    curios_core::{
        Advance, Applications, Argument, Atom, Build, Cost, Entry, Exhaustion, Free, Global,
        Hearing, InductDecl, Level, LevelHead, Names, Notation, Obtains, Polarity, Produced,
        Quality, Reads, ReduceError, Reducer, StructDecl, Subterm, Telescope, Term, Totality,
        UniverseConstraint, UniverseContext, UniverseError, Universes, Variance,
        instantiate_qualities,
    },
    curios_tracing::{FAILED, HOLDS, MISMATCH},
    std::{collections::HashMap, fmt, rc::Rc},
};

/// Why the certifier refused a term.
///
/// What an [`Error::Arity`] counted. One refusal, many tallies — a message reading `expected 1, found 0` with nothing to say what the 1 was would send a reader to the certifier's source to learn it was a universe level.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Counted {
    /// The levels an occurrence supplies, against the parameters its declaration's scheme binds.
    UniverseLevels,
    /// The sorts an occurrence states, against the ones its declaration leaves to its caller.
    Sorts,
    /// The parameters an occurrence supplies, or a constructor's telescope opens with, against the declaration's.
    Parameters,
    /// The indices an occurrence supplies, or the targets a constructor states, against the declaration's index telescope.
    Indices,
    /// The arguments of a call, against the parameters of the function's type or the foreign row.
    Arguments,
    /// The components a projection reaches past — the index it names plus one — against the tuple or structure it projects from.
    Components,
    /// A constructor value's payload, against its signature.
    Payload,
    /// A tuple or structure value's fields, against its telescope.
    Fields,
    /// An arm's binders, against the constructor's signature.
    ArmBinders,
}

impl fmt::Display for Counted {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(match self {
            Counted::UniverseLevels => "universe levels",
            Counted::Sorts => "sorts",
            Counted::Parameters => "parameters",
            Counted::Indices => "indices",
            Counted::Arguments => "arguments",
            Counted::Components => "components",
            Counted::Payload => "constructor payload",
            Counted::Fields => "fields",
            Counted::ArmBinders => "arm binders",
        })
    }
}

/// Every variant is a refusal, never a warning: reaching one means the certifier declined to certify the term, and a caller must treat that as rejection.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Error {
    /// Reduction failed — the budget ran out, or a partial intrinsic was folded outside its domain.
    Reduce(ReduceError),
    /// A variable with no binder. In a well-formed module this cannot happen, which is why it is an error rather than a stuck neutral: the certifier is checking a *finished* term.
    Unbound(Free),
    /// A position holding a bound variable no scope in it binds, `reach` binders out. A finished term has none, as it has no free local, and the two are told apart because nothing names this one: `Error::Unbound` carries the `Free` it refused, and an index with no binder has no identity to carry — only the depth it reaches, which is what a reader at another depth would have read it as.
    NotClosed { reach: usize },
    /// A reference to a declaration the environment does not hold: a definition with no entry, or a nominal type with no registry entry, so its fields, constructors, and result sort are all unknown.
    Undeclared(Global),
    /// A declaration under a name already declared: one the environment holds, whatever is declared under it, or one an earlier item of its module declares. A name is one declaration, so the second is refused whatever it is.
    Redeclared(Global),
    /// A type whose sort the certifier could not determine. Guessing here is the unsound direction, so it refuses. See the module documentation.
    Unclassified(Term),
    /// A term used as a universe that is neither `Type` nor `Prop`.
    NotASort(Term),
    /// A sort that states neither `Prop` nor `Type`: one whose quality is a declaration's parameter, or a metavariable elaboration left. Every rule that reads a sort reads which of the two it is, so the certifier judges a term only once each of its sorts states one, and a parameter is what a declaration is checked at every assignment of.
    OpenSort(Term),
    /// A declaration refused at one assignment of the sorts it leaves to its caller, `sorts` in the order it binds them. It is judged once at every assignment, each use standing at one of them, so a refusal at any is a refusal of the declaration.
    AtSorts {
        sorts: Vec<Quality>,
        refusal: Box<Error>,
    },
    /// A declaration leaving more sorts to its caller than [`UniverseContext::QUALITY_LIMIT`]: judging it at every assignment is two to that count judgments.
    TooManySorts { stated: usize },
    /// An elimination's goal is not a well-typed term landing in a sort. The goal is a claim the term makes about its own type — `infer` reads the elimination's type off it and `Sort::of` classifies a type-valued `match` by it — so a goal stating one sort while its arms inhabit another would be believed by both.
    NotAGoal {
        stated: Term,
        /// What typing the goal, or reading its type as a sort, met.
        refusal: Box<Error>,
    },
    /// A term arrived with a type other than the one required of it.
    Mismatch {
        inferred: Box<Term>,
        expected: Box<Term>,
    },
    /// A head applied to arguments that is not a function.
    NotAFunction(Term),
    /// A term projected from that has no components.
    NotATuple(Term),
    /// A projection whose slot is of something its head is no value of: a structure's slot read off a tuple or off a value of another structure, or a tuple's read off a structure's value. `named` is the structure the slot names, `None` for a tuple's.
    NotASlotOf {
        named: Option<Global>,
        head_type: Term,
    },
    /// A count that did not match — what was counted is [`Counted`], so the refusal names it.
    Arity {
        counted: Counted,
        expected: usize,
        actual: usize,
    },
    /// A written mark that is not its slot's: an argument's against its parameter's, or an arm binder's against its payload's. `counted` says which, and `position` counts from one.
    Mark {
        counted: Counted,
        position: usize,
        declared: Plicity,
        written: Plicity,
    },
    /// A proposition eliminated into a relevant result while carrying something a program could read back. Permitted only for an empty proposition or a singleton whose payload is entirely determined.
    LargeElimination(Global),
    /// Elaboration-only syntax, a metavariable, reached the certifier. The term was handed over before elaboration finished with it.
    NotCore(Term),
    /// A family's parameter or index, or a record's or a concept's parameter, that names `member`, declared with the declaration it indexes or reaching it back. Positivity walks no index binder type, which is sound only because nothing a declaration's own cycle declares is in scope there, and a family indexed by a family that holds it is induction-induction, which no decision admits.
    IndexedByItsGroup { member: Global },
    /// A case's payload or index target, or a record's or a concept's field, that reads the entries of its own item through `through`: a member it takes apart, builds a case or a literal of or projects off, a case of the item it names, or a declaration of another item it names that reads one of those entries or reaches one that does. Inside its item a member is its signature, and its entry is what the whole item makes: a telescope that read one would read what is still being made, which is induction-recursion, which no decision admits.
    ReadsItsGroup { through: Global },
    /// A term whose typing needs its own type while that typing is in progress, every local it names standing at the binder it stood at where that typing began: a derivation resting on its own conclusion, whose regress a walk would follow a level a turn.
    NeedsItsOwnTyping(Term),
    /// An elimination with no arm for this constructor, no catch-all, and no clash making the case impossible at the scrutinee's indices. An arm may be legitimately absent only when its index targets cannot equal the actuals; anything else is a stuck term inhabiting the goal.
    MissingArm { family: Global, tag: Atom },
    /// A value of a case, or an arm of an elimination, at a tag its family does not declare: the family is held, and has no case of that name.
    UndeclaredCase { family: Global, tag: Atom },
    /// A match naming a family its scrutinee is no value of: what a reading with no types reads the arms' payloads off is the family the match names, so it is held to the one the scrutinee's type states.
    ForeignFamily { named: Global, family: Global },
    /// A match stating the instance it eliminates over a family that is no proposition: a match that states one reads nothing of its closed scrutinee, which a proof's totality licenses and a value's does not, so a stated instance stands on a proposition alone.
    StatedOverData { family: Global },
    /// A match that takes a proposition into data, names its arm's payload and states no instance of the family it eliminates: stating none it would read the payload off its scrutinee's value, a proof irrelevance lets another stand in for, so a match that names a proof's payload in data states the instance the payload is read off.
    UnstatedOverProposition { family: Global },
    /// A recursive member whose type yields a sort, in a group whose recursion does not descend: typing reads a type's value, so assuming such a member at its declared type reads an unfolding that may not end, as `rec Bad : Type = Bad` would. A non-descending proof is proof totality's, which its obligation refuses as [`Error::NotTotal`], and a non-descending *value* recursion is not an error: `rec` is general recursion by design, and a program that loops is only a program that loops.
    NotDescending { type_: Box<Term> },
    /// A recursion not shown to end answers a type of which the certifier built no value: what a proof concludes of it would hold of no function that returns. `member` is the member's name where its group is an item's, and `None` for a group written in a term.
    NoValue {
        member: Option<Global>,
        type_: Box<Term>,
    },
    /// A recursive group that states it descends, and does not: `type_` is its first member's. Reduction unfolds a member out of every group that states it, so the statement is held to the calls the group makes before anything reads a member by value.
    StatesDescent { type_: Box<Term> },
    /// A declaration that is not strictly positive: `part` of `name` reaches back to `name` at a non-accepting polarity. Without this gate, `induct Bad | c(f : (Bad) -> False) end` inhabits `False` in four lines with no recursion at all.
    NotPositive {
        name: Global,
        part: DeclaredPart,
        polarity: Polarity,
    },
    /// A declaration whose strict positivity reads `family`, a family of the same walk whose own positivity was refused, so that it filed no vector. The declaration is refused for the read and no further: what the analysis would compute over the answer a family with no vector gets is the other's refusal, and no fact of this one.
    ReadsRefused { family: Global },
    /// A structure that reaches itself through record fields and function results alone: `part` of `name` leads back to `name` through a field of a structure, a component of a tuple or, at `Type`, a function's result at every step. Held through fields alone, it has no finite value, and the size order reads a field strictly below its record, so without this gate a type-level recursion on its fields descends without end on the open value a type is reduced under; held through a function's result, eta by the goal's type poses a goal at it again without end.
    HoldsItself { name: Global, part: DeclaredPart },
    /// A declaration carried as indifferent to a universe level its own telescopes mention. The item walk compared two instances of `name` on the carried vector's word, so a vector claiming an irrelevance the recomputation denies is a conversion nothing licensed.
    VarianceDenied { name: Global, level: usize },
    /// A constructor payload, uniform parameter, or field whose level exceeds the declaring family's result sort — the size condition that keeps an inductive from containing the universe it lives in.
    Oversized { domain: Level, bound: Level },
    /// A proof or a type that reaches something not known to terminate, or that is such a thing itself — an inline `rec` group that does not descend, or a call to a host row that diverges. Erasure deletes both halves, so a proof that may not terminate proves anything and a type that may not terminate reties the negative knot positivity forbids. `reached` names the offending definition, or is absent when the position is partial in itself and there is no name to blame.
    NotTotal {
        erased: Erased,
        reached: Option<Global>,
    },
    /// A proof that obtains a proposition from what is no value, and what the reading `found` of it: how it obtains it, and what is none, the application of a function no checker judged, or of a field of one, answering a type no total term is known to inhabit, or the function where the proof writes no application of it. Erasure deletes the proof unevaluated, so the program never computes what the proof took apart, and a function it handed the proof may not return there.
    FromNoValue { found: Box<FromNoValue> },
    /// A field of a `Prop`-sorted structure that is not a proof. Irrelevance identifies every inhabitant of a proposition, while projection reads a field back out without meeting any elimination guard, so an informative field hands two convertible values to the same projection — a type-valued field included.
    Informative { field: Box<Term> },
    /// An entrypoint that states no type to judge it at. Elaboration writes the type it judged the body at, so an entry without one did not come through it; inferring one here would accept a program against a contract nobody checked.
    UntypedEntry,
    /// A declaration whose universe constraints name something the declaration does not have: a parameter past its own count, or a metavariable elaboration should have solved. Either way the context cannot be instantiated, so assuming it means assuming something with no meaning.
    UnclosedUniverses,
    /// A declaration whose own universe constraints have no solution. The certifier *assumes* an item's constraints while checking it, so an unsatisfiable set is a hypothesis set from which everything follows: level questions stop being answered by the hierarchy and start being answered by the contradiction.
    UnsatisfiableUniverses,
    /// A universe instance whose stated levels do not satisfy the scheme's constraint set. The scheme declared `lower ≤ upper` over its parameters; at this instance's levels, under the hypotheses of the item being checked, the inequality does not hold — which is the route back to the paradox the hierarchy exists to exclude.
    UniverseInstance { lower: Level, upper: Level },
}

// Each refusal by the name its variant is declared under, what `wonder --false` and the soundness board name a refusal of the certifier's by: exhaustive, so a variant added or removed does not compile until it is named here.
variants!(Error {
    Reduce,
    Unbound,
    NotClosed,
    Undeclared,
    UndeclaredCase,
    ForeignFamily,
    StatedOverData,
    UnstatedOverProposition,
    Redeclared,
    Unclassified,
    NotASort,
    OpenSort,
    AtSorts,
    TooManySorts,
    NotAGoal,
    Mismatch,
    NotAFunction,
    NotATuple,
    NotASlotOf,
    Arity,
    Mark,
    LargeElimination,
    NotCore,
    IndexedByItsGroup,
    ReadsItsGroup,
    NeedsItsOwnTyping,
    MissingArm,
    NotDescending,
    NoValue,
    StatesDescent,
    NotPositive,
    ReadsRefused,
    HoldsItself,
    VarianceDenied,
    Oversized,
    NotTotal,
    FromNoValue,
    Informative,
    UntypedEntry,
    UnclosedUniverses,
    UnsatisfiableUniverses,
    UniverseInstance,
});

impl Exhaustion for Error {
    fn refusal(&self) -> Option<&ReduceError> {
        match self {
            Self::Reduce(error) => error.refusal(),
            // The budget running out at one assignment is the declaration's budget running out.
            Self::AtSorts { refusal, .. } => refusal.refusal(),
            _ => None,
        }
    }
}

impl From<ReduceError> for Error {
    fn from(error: ReduceError) -> Self {
        Error::Reduce(error)
    }
}

impl From<UniverseError> for Error {
    fn from(error: UniverseError) -> Self {
        Error::Reduce(ReduceError::Universe(error))
    }
}

impl Error {
    /// This refusal as a reader is told it, its terms and levels written by `notation`, which whoever reports it hands in under the policy it reports by.
    ///
    /// Universe instances are deliberately *not* suppressed in a certifier refusal, unlike an elaboration diagnostic: one is often *about* the universes. `convert.rs` records one reading "a ground `Type` against a `Type.{u}`", and erasing the instance would reduce that to `Type` against `Type` — the same reason `wonder --stage`'s dumps show them, since a reader looking at the checker wants the levels the checker is arguing about.
    pub fn rendered(&self, notation: &dyn Notation) -> String {
        self.rendered_stating(None, notation)
    }

    /// [`Error::rendered`] for a refusal of the declaration that states the type `stated`: one reached at an assignment of the sorts the declaration leaves to its caller restates that type read at the assignment. The refusal spells the declaration's terms at the assignment, where the declaration's text says `Sort`, so the type is where a reader sees which written `Sort` stood at which sort.
    pub(crate) fn rendered_stating(
        &self,
        stated: Option<&Term>,
        notation: &dyn Notation,
    ) -> String {
        Displayed(self, notation, stated).to_string()
    }
}

/// A refusal paired with the [`Notation`] its terms are written by — the parameter `Display::fmt` cannot take.
///
/// The third is the type the refused declaration states, where whoever renders the refusal holds the declaration: what a refusal at one assignment of the declaration's sorts restates at it ([`Error::rendered_stating`]).
struct Displayed<'a>(&'a Error, &'a dyn Notation, Option<&'a Term>);

/// Every arm below writes its term and level fields through the notation before interpolating them, so nothing a refusal names is written by any other printer.
impl fmt::Display for Displayed<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let notation = self.1;
        match self.0 {
            Error::Reduce(ReduceError::Exhausted {
                category,
                remaining,
                attempted,
            }) => write!(
                formatter,
                "the certifier's reduction budget ran out: {category} needed {attempted} units with {remaining} left"
            ),
            Error::Reduce(_) => formatter.write_str("reduction failed in the certifier"),
            Error::Unbound(name) => write!(formatter, "unbound name `{}`", name.faithful()),
            Error::NotClosed { reach } => write!(
                formatter,
                "a bound variable no scope binds, reaching {reach} binders out"
            ),
            Error::Undeclared(name) => {
                write!(
                    formatter,
                    "no declaration registered for `{}`",
                    name.faithful()
                )
            }
            Error::Redeclared(name) => {
                write!(formatter, "`{}` is already declared", name.faithful())
            }
            Error::Unclassified(type_) => {
                let type_ = notation.term(type_);
                write!(formatter, "cannot determine the sort of `{type_}`")
            }
            Error::NotASort(term) => {
                let term = notation.term(term);
                write!(formatter, "`{term}` is not a universe")
            }
            Error::OpenSort(term) => {
                let term = notation.term(term);
                write!(formatter, "`{term}` states neither `Prop` nor `Type`")
            }
            Error::AtSorts { sorts, refusal } => {
                let stated_at = sorts
                    .iter()
                    .map(|quality| match quality.is_prop() {
                        true => "`Prop`",
                        false => "`Type`",
                    })
                    .collect::<Vec<_>>()
                    .join(", ");
                write!(
                    formatter,
                    "with the sorts it leaves to its caller at {stated_at}"
                )?;
                if let Some(stated) = self.2 {
                    let stated = instantiate_qualities(stated, sorts);
                    let stated = notation.term(&stated);
                    write!(formatter, ", where it reads `{stated}`")?;
                }
                formatter.write_str(": ")?;
                Displayed(refusal, notation, None).fmt(formatter)
            }
            Error::TooManySorts { stated } => write!(
                formatter,
                "this declaration leaves {stated} sorts to its caller, past the {} one declaration may",
                UniverseContext::QUALITY_LIMIT,
            ),
            Error::NotAGoal { stated, refusal } => {
                let stated = notation.term(stated);
                write!(
                    formatter,
                    "`{stated}` is not a valid goal, which is well typed and lands in a sort: ",
                )?;
                Displayed(refusal, notation, None).fmt(formatter)
            }
            Error::Mismatch { inferred, expected } => {
                let inferred = notation.term(inferred);
                let expected = notation.term(expected);
                write!(formatter, "expected `{expected}`, found `{inferred}`")
            }
            Error::NotAFunction(type_) => {
                let type_ = notation.term(type_);
                write!(formatter, "`{type_}` is not a function type")
            }
            Error::NotATuple(type_) => {
                let type_ = notation.term(type_);
                write!(formatter, "`{type_}` has no components")
            }
            Error::NotASlotOf { named, head_type } => {
                let head_type = notation.term(head_type);
                match named {
                    Some(structure) => write!(
                        formatter,
                        "a slot of `{}` is read off a value of `{head_type}`",
                        structure.faithful()
                    ),
                    None => write!(
                        formatter,
                        "a tuple's slot is read off a value of `{head_type}`"
                    ),
                }
            }
            Error::Arity {
                counted,
                expected,
                actual,
            } => {
                write!(formatter, "{counted}: expected {expected}, found {actual}")
            }
            Error::Mark {
                counted,
                position,
                declared,
                written,
            } => {
                let spelled = |mark: &Plicity| match mark {
                    Plicity::Explicit => "plain",
                    Plicity::Implicit => "`@`",
                    Plicity::Witness => "`use`",
                };
                write!(
                    formatter,
                    "{counted}: the one at position {position} is written {}, and its slot is {}",
                    spelled(written),
                    spelled(declared)
                )
            }
            Error::LargeElimination(name) => write!(
                formatter,
                "cannot eliminate the proposition `{}` into a relevant result",
                name.faithful()
            ),
            Error::NotCore(term) => {
                let term = notation.term(term);
                write!(formatter, "`{term}` is elaboration-only syntax")
            }
            Error::IndexedByItsGroup { member } => write!(
                formatter,
                "a parameter or index names `{}`, which is declared with it or reaches it back",
                member.faithful()
            ),
            Error::ReadsItsGroup { through } => write!(
                formatter,
                "a payload or a field reads the cases or the fields of its own item through `{}`",
                through.faithful()
            ),
            Error::NeedsItsOwnTyping(term) => {
                let term = notation.term(term);
                write!(
                    formatter,
                    "typing `{term}` needs the type of `{term}` itself, which that typing is computing"
                )
            }
            Error::MissingArm { family, tag } => write!(
                formatter,
                "no arm for `{tag}` of `{}`, and its case is not impossible",
                family.faithful()
            ),
            Error::UndeclaredCase { family, tag } => write!(
                formatter,
                "`{}` declares no case `{tag}`",
                family.faithful()
            ),
            Error::ForeignFamily { named, family } => write!(
                formatter,
                "a match names `{}`, and its scrutinee is a value of `{}`",
                named.faithful(),
                family.faithful()
            ),
            Error::StatedOverData { family } => write!(
                formatter,
                "a match states the instance it eliminates over `{}`, which is no proposition",
                family.faithful()
            ),
            Error::UnstatedOverProposition { family } => write!(
                formatter,
                "a match reads the payload of the proposition `{}` into data and states no instance of it",
                family.faithful()
            ),
            Error::NotDescending { type_ } => {
                let type_ = notation.term(type_);
                write!(
                    formatter,
                    "a recursive proof or type at `{type_}` does not descend",
                )
            }
            Error::NoValue { type_, .. } => {
                let type_ = notation.term(type_);
                write!(
                    formatter,
                    "a recursion not shown to end answers `{type_}`, of which no value was found",
                )
            }
            Error::StatesDescent { type_ } => {
                let type_ = notation.term(type_);
                write!(
                    formatter,
                    "a recursive group states that it descends, and its member at `{type_}` does not",
                )
            }
            Error::UntypedEntry => {
                write!(formatter, "the entrypoint states no type to judge it at")
            }
            Error::UnclosedUniverses => write!(
                formatter,
                "this declaration's universe constraints name a parameter it does not declare",
            ),
            Error::UnsatisfiableUniverses => write!(
                formatter,
                "this declaration's universe constraints have no solution",
            ),
            Error::Informative { field } => write!(
                formatter,
                "a `Prop` structure carries an informative field at `{}`",
                notation.term(field),
            ),
            Error::NotTotal {
                erased,
                reached: Some(reached),
            } => write!(
                formatter,
                "a {erased} position reaches `{}`, which is not known to terminate",
                reached.faithful()
            ),
            Error::NotTotal {
                erased,
                reached: None,
            } => write!(
                formatter,
                "a {erased} position is not known to terminate: it is a non-descending recursion or an exit",
            ),
            Error::FromNoValue { found } => {
                let how = match &found.obtaining {
                    Obtaining::NoArm => "a match with no arm".to_string(),
                    Obtaining::Index => "a match refining an index".to_string(),
                    Obtaining::Payload => "an arm using a payload that may be a proof".to_string(),
                    Obtaining::Field => "a projection of a field that may be a proof".to_string(),
                    Obtaining::Lemma(lemma) => format!("handing it to `{}`", lemma.faithful()),
                    Obtaining::Law => "handing it to a law".to_string(),
                };
                write!(
                    formatter,
                    "a proof obtains a proposition by {how} from what `{}` stands for, which is no value: a proof obtains a proposition only from a value",
                    notation.term(&found.applied),
                )
            }
            Error::NotPositive {
                name,
                part,
                polarity,
            } => write!(
                formatter,
                "`{}` of `{}` reaches back to it at {polarity:?}, which is not strictly positive",
                named_part(part),
                name.faithful()
            ),
            Error::ReadsRefused { family } => write!(
                formatter,
                "it reads `{}`, whose own strict positivity was refused",
                family.faithful()
            ),
            Error::HoldsItself { name, part } => write!(
                formatter,
                "`{}` of `{}` reaches back to it through record fields and function results alone, so it has no finite value or no end to its eta",
                named_part(part),
                name.faithful()
            ),
            Error::VarianceDenied { name, level } => write!(
                formatter,
                "`{}` is carried as indifferent to its universe level {level}, which its declaration mentions",
                name.faithful()
            ),
            Error::Oversized { domain, bound } => write!(
                formatter,
                "a declaration domain at level `{}` exceeds its family's `{}`",
                notation.level(domain),
                notation.level(bound),
            ),
            Error::UniverseInstance { lower, upper } => write!(
                formatter,
                "this instance does not satisfy its scheme's `{} <= {}`",
                notation.level(lower),
                notation.level(upper),
            ),
        }
    }
}

/// The piece of a declaration a refused path leaves from, as a refusal names it: a payload by its constructor, a field by its label, or the declaration whole.
fn named_part(part: &DeclaredPart) -> String {
    let member = |member: &MemberLabel| match member {
        MemberLabel::Written(label) => label.clone(),
        MemberLabel::Place(place) => place.to_string(),
    };
    match part {
        DeclaredPart::Payload {
            constructor,
            member: payload,
        } => format!("{constructor}({})", member(payload)),
        DeclaredPart::Field(field) => member(field),
        DeclaredPart::Whole => "this declaration".to_string(),
    }
}

impl Judge for Certifier<'_> {
    fn sort_below(&mut self, type_: &Term, universe: &Term) -> Result<bool, Self::Error> {
        let unread = |error: &Error| {
            matches!(
                error,
                Error::Unclassified(_) | Error::NotASort(_) | Error::OpenSort(_)
            )
        };
        let below = match Sort::of(self, type_) {
            Ok(sort) => sort,
            Err(error) if unread(&error) => return Ok(false),
            Err(error) => return Err(error),
        };
        let above = match as_sort(self, universe) {
            Ok(sort) => sort,
            Err(error) if unread(&error) => return Ok(false),
            Err(error) => return Err(error),
        };

        Ok(match (below, above) {
            (Sort::Type(lower), Sort::Type(upper)) | (Sort::Prop(lower), Sort::Prop(upper)) => {
                self.level_leq(&lower, &upper)
            }
            _ => false,
        })
    }

    /// Typing's reduction, by its door ([`Reducer::reduce_forced`]): the term read by value, its questions asked of this checker's conversion.
    fn force_asking(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(Reducer::reduce_forced(self, term.clone())?)
    }

    /// Conversion's lookup, by value (`ByValue::looked_up`).
    fn looked_up(&mut self, term: &Term) -> Result<Option<Term>, Self::Error> {
        looked_up(self, term)
    }

    /// An operation's off its signature, and a call's as a neutral's, by value (`ByValue::synth_neutral`).
    fn answered_type(&mut self, term: &Term) -> Result<Option<Term>, Self::Error> {
        match &**term {
            Subterm::Intrinsic(intrinsic) => {
                Ok(match intrinsic.signature(&self.syntax()).produced {
                    Produced::Fixed(produced) => Some(produced),
                    Produced::Sort => None,
                })
            }
            Subterm::Apply(apply)
                if matches!(&*apply.head, Subterm::Instance(_))
                    || apply.head.as_rec_proj().is_some() =>
            {
                synth_neutral(self, term)
            }
            _ => Ok(None),
        }
    }

    /// The parameters opened as the sort rules open a function type's (`func_sort`): in a bracket of the scope, each minted and assumed at its domain.
    fn under_parameters<R>(
        &mut self,
        telescope: &Telescope<Term, Term>,
        walk: impl FnOnce(&mut Self, Vec<Argument>, Term) -> R,
    ) -> R {
        self.scoped(|certifier| {
            let mut cursor = telescope.cursor();
            let mut arguments = Vec::new();
            while let Some(Entry { mark, domain, .. }) = cursor.entry() {
                let parameter = certifier.advance_assumed(&mut cursor, &domain);
                arguments.push(Argument {
                    term: Term::free_var(&parameter),
                    plicity: mark,
                });
            }
            let answer = cursor.body().expect("a cursor past every entry");

            walk(certifier, arguments, answer)
        })
    }
}

/// The certifier's context: what is in scope, what may unfold, and how much work a judgment may spend.
///
/// Deliberately small, and deliberately *composed*. The elaborator's `Context` carries fifteen-odd stores — caches, parked goals, refinement layers, a metavariable heap — and each is a place where an answer can come from something other than the term in hand. Here each independent job is a component that states its own invariants, and what remains is the composition and the couplings that genuinely cross it.
///
/// One coupling that would cross it does not arise. A definition rewritten under its name would make every remembered reduct stale, which is a fact about the environment *and* `Memos`; the environment refuses the write, so neither component has to know the other exists.
///
/// Growing this struct is how independence gets lost. A new *component* should have to argue for itself.
pub struct Certifier<'s> {
    /// What the walk in progress has opened.
    scope: Scope,
    /// What a judgment may consume, and what it has.
    spend: Spend,
    /// Remembered answers, handed back rather than re-derived: the certifier asks them of a memo it is right under whatever that remembers ([`Memo`]), and a compile's remembers each for as long as what it read stands ([`Memos`]).
    memos: Box<dyn Memo>,
    /// The erased positions this walk recorded — an output, not an input.
    positions: Positions,
    /// The recursive calls this walk typed, and each checked group's verdict — an output, not an input.
    calls: Calls,
    /// What the item being judged has read of other items — an output, not an input.
    reads: ReadRecorder,
    /// Top-level definitions and the nominal registry: what this walk wrote, over the units it was seeded with, each read where it stands.
    globals: Environment<'s>,
    /// The registered spellings this walk may need to *state* a type — today the propositions the guarded operations take as bounds, read through `Intrinsic::signature`.
    ///
    /// Handed in rather than defaulted, and deliberately not optional. An absent registry could only mean skipping the bound check, and a check that silently does not run is worse than one that is missing outright: the certifier would report a verdict it had not reached.
    syntax: SyntaxRegistry,
    /// The constraint set of the item being checked — its own declared hypotheses, assumed while its parameters are held abstract. A generic definition is valid exactly when it checks *under* its constraints, so the level judgments below consult these; discarding them would refuse a correct polymorphic definition.
    ///
    /// The one field with no component of its own: it is a single vector replaced wholesale at each declaration boundary, and wrapping it would state nothing the type does not.
    assumed: Vec<UniverseConstraint>,
    /// How many universe parameters the item being checked binds, replaced with `assumed` at each declaration boundary: every level its scope states names one below it, so a parameter from here up is one nothing in scope names ([`Driver::universe_floor`]).
    universe_parameters: usize,
    /// Which terms the closed machine takes ([`Acceleration`]): every one in its domain, for a certifier a compile makes.
    machine: &'static dyn Acceleration,
    /// The terms [`infer()`] is typing, each from where its typing begins to where it ends, with how many binders the walk had opened where each of its typings in progress began, innermost last: one asked for again in between, under the binders it named then, is refused ([`Error::NeedsItsOwnTyping`]).
    typing: HashMap<Term, Vec<u64>>,
    /// The hearing this walk was handed, where a declaration's judgments are asked for, open only while it judges an item declaring that one ([`Certifier::judging`]). Not a component of the judgment: nothing a judgment concludes reads it, and it writes what it is told of where it was asked.
    hearing: Option<Rc<Hearing>>,
}

/// What a judgment the certifier decided concludes, in the words a hearing writes it in.
fn concluded(decided: &Result<bool, Error>) -> &'static str {
    match decided {
        Ok(true) => HOLDS,
        Ok(false) => MISMATCH,
        Err(_) => FAILED,
    }
}

/// What a typing the certifier decided concludes, in the words a hearing writes it in: a term apart from the type it is checked against is a mismatch, and any other refusal a judgment stopped short of a verdict.
fn typed<T>(typing: &Result<T, Error>) -> &'static str {
    match typing {
        Ok(_) => HOLDS,
        Err(Error::Mismatch { .. }) => MISMATCH,
        Err(_) => FAILED,
    }
}

/// Where [`Certifier::open_bracket`] found the scope and the call recorder standing, for [`Certifier::close_bracket`] to retract them to.
struct Bracket {
    scope: Mark,
    calls: CallsMark,
}

impl<'s> Certifier<'s> {
    /// A certifier that may spend `budget` reduction steps per judgment, stating types through `syntax`.
    pub fn new(budget: u64, syntax: SyntaxRegistry) -> Self {
        Self {
            scope: Scope::default(),
            spend: Spend::new(budget),
            memos: Box::new(Memos::new()),
            positions: Positions::default(),
            calls: Calls::default(),
            reads: ReadRecorder::default(),
            globals: Environment::default(),
            syntax,
            assumed: Vec::new(),
            universe_parameters: 0,
            machine: &Accelerable,
            typing: HashMap::new(),
            hearing: None,
        }
    }

    /// Hand this walk `hearing`, open while it judges an item declaring the declaration asked, which its reduction answers ([`Reducer::hearing`]).
    pub(crate) fn hear(&mut self, hearing: Option<Rc<Hearing>>) {
        self.hearing = hearing;
    }

    /// The registered spellings this walk states types through.
    pub(crate) fn syntax(&self) -> SyntaxRegistry {
        self.syntax
    }

    /// Start this certifier's environment from `globals` — the scope an earlier walk established — rather than from nothing.
    ///
    /// Set wholesale, where [`Certifier::define`] writes one name and refuses a held one: a certifier is seeded before it has judged anything, so what it starts from is what every judgment of its walk reads. Nothing is brought in: a name of the scope is read where its unit holds it.
    pub(crate) fn seed(&mut self, globals: &'s Globals<'s>) {
        self.globals.seed(globals);
    }

    /// Read the declarations this walk adopts ([`Certifier::adopt`]), and those of `unvisited` once it has passed them ([`Certifier::at`]), where `baseline` holds them.
    pub(crate) fn over(&mut self, baseline: Filed<'s>, unvisited: Unvisited<'s>) {
        self.globals.over(baseline, unvisited);
    }

    /// Stand at `place` in the module being judged over a baseline: every declaration the walk does not visit stored before it is read from here on.
    pub(crate) fn at(&mut self, place: usize) {
        self.globals.at(place);
    }

    /// Whether `name` is a declaration of the module the walk does not visit, over a baseline, and has passed: one the baseline answers for, as it would for one the walk adopted.
    pub(crate) fn passed(&self, name: &Global) -> bool {
        self.globals.passed(name)
    }

    /// The baseline's verdict on `name`, where `name` is a declaration the walk does not visit and has passed: what the walk's own classification is read beside.
    pub(crate) fn passed_totality(&self, name: &Global) -> Option<Totality> {
        self.globals.passed_totality(name)
    }

    /// Take the definition `name` as the baseline this walk is over holds it, unjudged, as [`Certifier::define`] records one. Refused as [`Error::Redeclared`] where a definition already stands under `name`, and where the baseline holds none.
    pub(crate) fn adopt(&mut self, name: &Global) -> Result<(), Error> {
        self.globals.adopt(name)
    }

    /// The remembered type of `term`, with nothing spent and nothing minted.
    ///
    /// **Nothing minted**, as no hit mints: [`Spend`]'s module documentation states why, and what it gives up.
    ///
    /// **Read off the scope where it is.** A term naming a local is typed off the binders in scope, and a term typed while a case equation is in force is filed as one that may rest on it — the machine stands aside under an equation for that reason. Such a type is filed beside the binders it was inferred under and taken only while they stand, in a table cleared wherever an equation moves or a local is re-typed; [`Memos`] states the two lives.
    ///
    /// **Never a term naming a member of a group whose body is being checked.** A recursive call is an application of that local, recorded where it is typed and graded against the member whose body states it. A hit types nothing, so a term that can hold a call is typed at every occurrence: one body stated by two members holds a call from each.
    ///
    /// **With whether its typing closed a group that does not descend**, which the hit counts again, as the typing it stands for did ([`Calls::recall_partial`](calls::Calls::recall_partial)).
    pub(crate) fn infer_hit(&self, term: &Term) -> Option<(Term, bool)> {
        if self.calls.names_member(term) {
            return None;
        }

        self.standing(self.memos.infer(term, self.has_refinements()))
    }

    /// Remember `term`'s type, and whether its typing closed a group that does not descend, under the life and the refusal [`Certifier::infer_hit`] reads it by.
    pub(crate) fn infer_store(&mut self, term: Term, type_: Term, closed: bool) {
        if !self.calls.names_member(&term) {
            self.memos.store_infer(
                term,
                self.has_refinements(),
                self.scope.prefix(),
                (type_, closed),
            );
        }
    }

    /// Whether `term` is remembered to check at `expected`, as [`Certifier::infer_hit`] remembers a type and under its refusal: `Some`, with whether its check closed a group that does not descend.
    pub(crate) fn check_hit(&self, term: &Term, expected: &Term) -> Option<bool> {
        if self.calls.names_member(term) {
            return None;
        }

        self.standing(self.memos.checked(term, expected, self.has_refinements()))
    }

    /// Remember that `term` checks at `expected`, and whether its check closed a group that does not descend.
    pub(crate) fn check_store(&mut self, term: &Term, expected: &Term, closed: bool) {
        if !self.calls.names_member(term) {
            self.memos.store_checked(
                term,
                expected,
                self.has_refinements(),
                self.scope.prefix(),
                closed,
            );
        }
    }

    /// A remembered answer, where it is the declaration's or the binders it was read under all still stand.
    fn standing<T>(&self, remembered: Option<(Option<Prefix>, T)>) -> Option<T> {
        let (prefix, answer) = remembered?;

        prefix
            .is_none_or(|prefix| self.scope.stands(prefix))
            .then_some(answer)
    }

    /// What classifying the stuck operation `term` found, where it is remembered ([`Memos::classification`]).
    pub(crate) fn classification(&self, term: &Term) -> Option<Rc<Classification>> {
        self.memos.classification(term)
    }

    /// Assume `universes`' constraints for the item about to be checked, and take the count of its parameters, replacing the previous item's. Like [`Certifier::restore_budget`], this is a declaration-boundary reset.
    pub fn assume_universes(&mut self, universes: &UniverseContext) {
        self.assumed = universes.constraints.clone();
        self.universe_parameters = universes.parameter_count;
    }

    /// Whether `lower ≤ upper` — structurally, or through the assumed constraints of the item being checked.
    pub(crate) fn level_leq(&self, lower: &Level, upper: &Level) -> bool {
        lower.structurally_leq(upper) || entails(&self.assumed, lower, upper)
    }

    /// Whether two levels are equal under the assumed constraints — mutual [`Certifier::level_leq`], with syntactic equality as the fast path.
    pub(crate) fn level_eq(&self, left: &Level, right: &Level) -> bool {
        left == right || (self.level_leq(left, right) && self.level_leq(right, left))
    }

    /// Whether two instances are one: the sorts they state the same, and [`Certifier::level_eq`] pointwise over their levels. Two instances apart in a sort are two types, whatever their levels.
    pub(crate) fn universes_eq(&self, left: &Universes, right: &Universes) -> bool {
        left.qualities == right.qualities
            && left.levels.len() == right.levels.len()
            && left
                .levels
                .iter()
                .zip(&right.levels)
                .all(|(this, that)| self.level_eq(this, that))
    }

    /// [`Certifier::universes_eq`] with the levels compared at the positions the family `name` is invariant in: a level its vector calls irrelevant is compared at nothing, and the sorts two instances state are compared whatever the vector says. A name the registry does not hold, or a position its vector does not reach, compares its level, which is what every level was compared at before a vector existed.
    pub(crate) fn instances_eq(&self, name: &Global, left: &Universes, right: &Universes) -> bool {
        left.qualities == right.qualities
            && left.levels.len() == right.levels.len()
            && left
                .levels
                .iter()
                .zip(&right.levels)
                .enumerate()
                .all(|(index, (this, that))| {
                    self.variance(name, index) == Variance::Irrelevant || self.level_eq(this, that)
                })
    }

    /// The family `name`'s variance in its `index`th universe parameter, by the vector this walk or the walk over its unit filed for it: a read of the family's signature, as a read of its registry entry is. The vector the entry carries is elaboration's and is read by no comparison.
    fn variance(&self, name: &Global, index: usize) -> Variance {
        self.reads.signature(name);
        self.globals.variance(name, index)
    }

    /// File the variance vector the walk computed, or adopted, for the registry entry under `name`: what every later comparison of two of the family's instances reads.
    pub(crate) fn file_variances(&mut self, name: &Global, vector: Vec<Variance>) {
        self.globals.file_variances(name, vector);
    }

    /// Verify a stated instance satisfies its scheme's constraint set: each declared `lower ≤ upper`, instantiated at this occurrence's levels, must hold under the assumed constraints of the item being checked.
    ///
    /// A constraint level naming a parameter the instance does not supply is refused rather than kept: an unsubstituted scheme parameter would be misread as one of the ambient item's, which is the accepting direction.
    ///
    /// The instance's *width* is checked first, and separately, because the constraint loop cannot see it. A scheme with an empty constraint set never enters the guard above at all, and the guard only ever covered levels appearing in constraints — while every one of the declaration's own terms is instantiated at these same levels by the callers below. There an unsupplied parameter is not refused but left as it stands by `instantiate_universes`, which for a short instance is a capture, landing the declaration's parameter on the ambient item's of the same index. This is the same hazard the paragraph above names, at the position it does not reach.
    pub(crate) fn check_instance(
        &self,
        context: &UniverseContext,
        universes: &Universes,
    ) -> Result<(), Error> {
        let levels = &universes.levels;
        if levels.len() != context.parameter_count {
            return Err(Error::Arity {
                counted: Counted::UniverseLevels,
                expected: context.parameter_count,
                actual: levels.len(),
            });
        }
        // The sorts are counted as the levels are, and each states one: a term is judged at one assignment of its declaration's, so an instance in it names no parameter.
        if universes.qualities.len() != context.quality_count {
            return Err(Error::Arity {
                counted: Counted::Sorts,
                expected: context.quality_count,
                actual: universes.qualities.len(),
            });
        }
        if let Some(open) = universes
            .qualities
            .iter()
            .find(|quality| !quality.is_ground())
        {
            return Err(Error::OpenSort(Term::sort_at(*open, Level::zero())));
        }

        let instantiate = |level: &Level| -> Result<Level, Error> {
            if level.params().any(|param| param.0 >= levels.len()) {
                return Err(Error::UniverseInstance {
                    lower: level.clone(),
                    upper: level.clone(),
                });
            }

            Ok(level.substitute(|head| match head {
                LevelHead::Param(param) => levels.get(param.0).cloned(),
                LevelHead::Meta(_) => None,
            })?)
        };

        for constraint in &context.constraints {
            let lower = instantiate(&constraint.lower)?;
            let upper = instantiate(&constraint.upper)?;

            if !self.level_leq(&lower, &upper) {
                return Err(Error::UniverseInstance { lower, upper });
            }
        }

        Ok(())
    }

    /// Record a top-level definition: `name : type_ = value`, generalized over `universes`.
    ///
    /// Refused as [`Error::Redeclared`] where a definition already stands under `name`. A definition is written once: a judgment made and a reduct remembered are about what its name meant when they were, and nothing lets it mean anything else afterwards. Of what else the environment holds, only a family's entry is stated again, by the walk that judges it (`Certifier::restate_induct`).
    pub fn define(
        &mut self,
        name: &Global,
        type_: &Term,
        value: &Term,
        universes: &UniverseContext,
    ) -> Result<(), Error> {
        self.globals
            .insert(name, type_, Some(value), None, universes)
    }

    /// [`Certifier::define`] with the sort `value` inhabits where it is a type and the walk checked it at one ([`curios_core::Definition::value_sort`]).
    pub(crate) fn define_sorted(
        &mut self,
        name: &Global,
        type_: &Term,
        value: &Term,
        value_sort: Option<&Term>,
        universes: &UniverseContext,
    ) -> Result<(), Error> {
        self.globals
            .insert(name, type_, Some(value), value_sort, universes)
    }

    /// Record a top-level name with a type and no body: an assumption that never unfolds, so a permanent neutral. A walk records a definition marked a proof so ([`curios_core::Definition::proof`]), once its body is checked; every other item is defined with its body, and a `foreign` is a term `infer` types rather than a name, so the other callers are the fixtures that need an opaque head. Refused where a definition already stands under `name`, as [`Certifier::define`] is.
    pub fn declare(
        &mut self,
        name: &Global,
        type_: &Term,
        universes: &UniverseContext,
    ) -> Result<(), Error> {
        self.globals.insert(name, type_, None, None, universes)
    }

    /// Register an `induct` declaration's registry entry, refused where one already stands under `name`.
    pub fn declare_induct(&mut self, name: &Global, declaration: &InductDecl) -> Result<(), Error> {
        self.globals.declare_induct(name, declaration)
    }

    /// Hold `declaration` in place of the module's own `induct` entry under `name`, which the walk registered with no payload stating a proof: the declaration that declares it was judged, and states its own.
    pub(crate) fn restate_induct(&mut self, name: &Global, declaration: &InductDecl) {
        self.globals.restate_induct(name, declaration);
    }

    /// Register a `struct` declaration's registry entry, refused where one already stands under `name`.
    pub fn declare_struct(&mut self, name: &Global, declaration: &StructDecl) -> Result<(), Error> {
        self.globals.declare_struct(name, declaration)
    }

    /// File the polarity vector the walk computed, or adopted, for the registry entry under `name`: what every later judgment that composes through the family reads.
    pub(crate) fn file_polarities(&mut self, name: &Global, vector: Vec<Polarity>) {
        self.globals.file_polarities(name, vector);
    }

    /// File how the definition `name`, which the walk judged or took, applies its parameters: what every later judgment that hands it a callback reads.
    pub(crate) fn file_applications(&mut self, name: &Global, applications: Applications) {
        self.globals.file_applications(name, applications);
    }

    /// How the definition `name` applies its parameters, by what this walk or the walk over its unit filed: a read of its signature, as a read of its verdict is.
    pub(crate) fn applications(&self, name: &Global) -> Option<Applications> {
        self.reads.signature(name);
        self.globals.applications(name).cloned()
    }

    /// File what applying the definition `name`, which the walk judged or took, is: what every later proof that calls it reads.
    pub(crate) fn file_obtains(&mut self, name: &Global, obtains: Obtains) {
        self.globals.file_obtains(name, obtains);
    }

    /// What applying the definition `name` is, by what this walk or the walk over its unit filed: a read of its signature, as a read of its verdict is.
    pub(crate) fn obtains(&self, name: &Global) -> Option<Obtains> {
        self.reads.signature(name);
        self.globals.obtains(name).cloned()
    }

    /// A read of the verdict on `name`, which an item or the entry reaches outside itself, before it is judged ([`Totals::outside`](crate::Totals::outside)): a read of its signature, as typing a mention is, and the one read of a name mentioned where no rule types, an arm no reduction takes.
    pub(crate) fn read_verdict(&self, name: &Global) {
        self.reads.signature(name);
    }

    /// How the family `name` uses its parameter at `index`, by the vector this walk or the walk over its unit filed for it: a read of the family's signature, as a read of its registry entry is.
    pub(crate) fn polarity(&self, name: &Global, index: usize) -> Polarity {
        self.reads.signature(name);
        self.globals.polarity(name, index)
    }

    /// Record that this walk refused the strict positivity of the registry entry under `name`, which so files no vector.
    pub(crate) fn refuse_positivity(&mut self, name: &Global) {
        self.globals.refuse_positivity(name);
    }

    /// Whether this walk refused the strict positivity of the family `name`: a read of its signature, as [`Certifier::polarity`] is.
    pub(crate) fn positivity_refused(&self, name: &Global) -> bool {
        self.reads.signature(name);
        self.globals.positivity_refused(name)
    }

    /// Whether a walk judged the family `name` and filed its polarity vector: a read of its signature, as [`Certifier::polarity`] is.
    pub(crate) fn judged(&self, name: &Global) -> bool {
        self.reads.signature(name);
        self.globals.judged(name)
    }

    pub(crate) fn induct_decl(&self, name: &Global) -> Option<&InductDecl> {
        self.reads.signature(name);
        self.globals.induct_decl(name)
    }

    /// Which payloads of the constructor `tag` of `family` its entry states are proofs, `None` where no entry states it: what the closed machine binds an arm's payloads by. Noted as no read, since a mark decides no judgment.
    pub(crate) fn payload_proofs(&self, family: &Global, tag: &Atom) -> Option<Vec<bool>> {
        self.globals
            .induct_decl(family)
            .and_then(|declaration| declaration.payload_proofs(tag))
    }

    pub(crate) fn struct_decl(&self, name: &Global) -> Option<&StructDecl> {
        self.reads.signature(name);
        self.globals.struct_decl(name)
    }

    /// What the item being judged has read of other items since the last take, leaving nothing behind for the next.
    pub(crate) fn take_reads(&mut self) -> Reads {
        self.reads.take()
    }

    /// Judge the item declaring `own` from here on, none for what is no item: what is read is noted for it, leaving out what it reads of itself ([`ReadRecorder::judging`]), and the hearing is open where it declares the declaration asked ([`Hearing::open`]).
    pub(crate) fn judging(&mut self, own: Vec<Global>) {
        if let Some(hearing) = &self.hearing {
            hearing.open(&own);
        }
        self.reads.judging(own);
    }

    /// Open a binder: bring `name : type_` into scope for the walk in progress.
    ///
    /// Locals are a stack, and closing them is `Certifier::scoped`'s job rather than the caller's — it is the only bracket there is, so a binder opened here is closed on every path out of the walk that opened it.
    ///
    /// **Nothing the certifier mints afterwards can be `name`.** A local a caller hands in was minted by a counter the certifier never saw, so the certifier's own is raised past it here, where it enters the context, rather than to a floor the caller computes. A binder the certifier minted itself is already below its counter, so raising it for one changes nothing. A local that is never assumed is refused before any judgment meets it (`curios_core::free_locals_of`).
    pub fn assume(&mut self, name: &Free, type_: &Term) {
        self.assume_as(name, type_, false);
    }

    /// [`Certifier::assume`] for a member of a group that does not descend, in the group's tail: it stands for nothing there, as it does in the group's bodies, and what names it encloses a group that does not descend, which a position recorded of a term naming it bears ([`Certifier::record_checked`]).
    pub(crate) fn assume_partial(&mut self, name: &Free, type_: &Term) {
        self.assume_as(name, type_, true);
    }

    fn assume_as(&mut self, name: &Free, type_: &Term, partial: bool) {
        self.spend.reserve(name.index());
        // A re-typed local is what a remembered sort of a type naming it was read off, and what a comparison that looked its type up was decided by.
        if self.scope.assume(name, type_, partial) {
            self.memos.begin_equations();
        }
    }

    /// Open a `let`'s binder: [`Certifier::assume`] for a local that stands for `value`, which the caller has checked at `type_` — `encloses_partial` saying that check enclosed a group that does not descend.
    ///
    /// **Binding over a local that stood for nothing reads it again wherever the scope named it.** An arm binds each variable its case solves over the binder that opened it, and the tail of a recursive group that descends binds each member over the local its bodies were checked over; what the scope already holds of other locals — a type, a `let`'s value — was taken while the local stood for nothing, and may name it. Every local whose type names it is assumed again at that type with the value substituted, and every `let` whose value names it bound again ([`Certifier::read_again`]), here rather than by a caller, so no binding leaves the scope holding a term that hands reduction a `let`-bound name, which reduction refuses to meet.
    ///
    /// **A `let` is bound for typing and read by value by everything else.** The tail is typed over the binder, so a value named twice is typed once; a variable is typed by the binder's type. Whatever reads a term for more than its type is handed the term with the name unfolded ([`Certifier::by_value`]), which is the term a substituted `let` leaves, so reduction's tables, an arm's equations, the recorded positions and the graded calls are keyed and read as they are where a `let` is substituted. The local stands for one value for as long as its opening does, so what the typing tables remember of a term naming it stays true while its binder stands — the life they have.
    pub(crate) fn bind(&mut self, name: &Free, type_: &Term, value: &Term, encloses_partial: bool) {
        self.bind_as(name, type_, value, encloses_partial, false);
    }

    /// Mark `name`, a `let` just bound, as a value the program computes before the tail, which a recorded position reads by name ([`Scope::recorded`]).
    pub(crate) fn compute(&mut self, name: &Free) {
        self.scope.compute(name);
    }

    /// [`Certifier::bind`] for a variable an arm's index inversion solved, bound to its solution: typing and reduction read it by its solution, and a graded call as written ([`Certifier::graded`]).
    pub(crate) fn bind_solved(&mut self, name: &Free, type_: &Term, solution: &Term) {
        self.bind_as(name, type_, solution, false, true);
    }

    fn bind_as(
        &mut self,
        name: &Free,
        type_: &Term,
        value: &Term,
        encloses_partial: bool,
        solved: bool,
    ) {
        self.spend.reserve(name.index());
        let over_nothing = self.scope.assumes(name);
        // A local bound again stands for another value, which is what a term naming it was typed through: the typings go, and nothing else does, since every other table is keyed by value and names no `let`.
        if self
            .scope
            .bind(name, type_, value, encloses_partial, solved)
        {
            self.memos.begin_sizes();
        }
        if over_nothing {
            self.read_again(&[(*name, value.clone())]);
        }
    }

    /// Read what the scope holds again under `bound`, a local just bound over one that stood for nothing: assume every local whose type names it at that type with the value substituted — the shared [`retyped`], which the elaborator's arms apply too — and bind again every `let` whose value names it. The shadows are what a lookup finds, and the bracket the binding stands in retracts them with it.
    ///
    /// **A `let` is moved where its value, read by value, names the local bound.** Its value was read while the local stood for nothing, so it names the local still; bound again, it stands for what a substituted `let` would have left in its place. One the binding only re-types is bound again at the value it had — assumed, it would stand for nothing.
    ///
    /// **Bound again from the value as written, in scope order.** A `let`'s value names the `let`s before it and the local just bound, so with those already bound again its own value is its written one read by value where they now stand, and graded where they stand for a call: a local an arm's index inversion solved stays as written there, since the size order reads nothing an inversion concluded, so a `let` over one is graded as the local itself is. Substituting through each value by value instead would walk, for every `let` in scope, everything beneath it — the square of a chain of `let`s at every binding.
    fn read_again(&mut self, bound: &[(Free, Term)]) {
        let locals = self
            .local_names()
            .into_iter()
            .zip(self.local_types())
            .collect::<Vec<_>>();
        let retyped = retyped(&*self, &locals, bound);
        let lets = self.bound_locals();

        for (name, type_) in &retyped {
            if !lets.iter().any(|local| local.name == *name) {
                self.assume(name, type_);
            }
        }
        let names = Names::new(bound.iter().map(|(name, _)| *name));
        for local in &lets {
            // The innermost of the name's re-typings, which is the one a lookup finds.
            let specialized = retyped
                .iter()
                .rev()
                .find(|(name, _)| *name == local.name)
                .map(|(_, type_)| type_);
            let moved = local.value.mentions_any(&names);

            if moved || specialized.is_some() {
                self.bind_as(
                    &local.name,
                    specialized.unwrap_or(&local.type_),
                    &local.written,
                    local.encloses_partial,
                    local.solved,
                );
            }
        }
    }

    /// `term` by value, where typing reads it for more than its type — see the scope's `by_value`: made where the term is read, so no binding between could leave it naming a `let`-bound local. A reading's door unfolds what it is handed the same way ([`ByValue`]).
    pub(crate) fn by_value(&self, term: &Term) -> Term {
        self.scope.by_value(term)
    }

    /// `term` as a graded call reads it — see the scope's `graded`.
    pub(crate) fn graded(&self, term: &Term) -> Term {
        self.scope.graded(term)
    }

    /// The `let`-bound locals in scope — see the scope's `bound_locals`.
    pub(crate) fn bound_locals(&self) -> Vec<LetBound> {
        self.scope.bound_locals()
    }

    /// Step `walk` past its next binder: mint one from the entry's hint, open it at `domain`, and hand it back for the caller's own capture.
    pub(crate) fn advance_assumed(&mut self, walk: &mut impl Advance, domain: &Term) -> Free {
        let binder = walk.advance_fresh(|hint| self.fresh(hint));
        self.assume(&binder, domain);
        binder
    }

    /// Run `walk` with every binder it opened — and every case equation it assumed — closed again afterwards, on the failing path as well as the succeeding one.
    ///
    /// **The only way to open a binder scope.** [`Scope`]'s `mark` and `retract` are `pub(super)` and the bracket's two steps are their only caller anywhere ([`Certifier::open_bracket`], [`Certifier::close_bracket`]), taken by this and by a reading's own ([`ByValue::scoped`]), which is what makes that true. A judgment that opened a binder and returned early would leave it in scope for every judgment after it, and no amount of care spread over a dozen call sites makes that structural. Written as a bracket rather than a guard object because the walks it wraps take `&mut Certifier` throughout, and a guard holding the borrow would leave them nothing to be called with.
    pub(crate) fn scoped<T>(&mut self, walk: impl FnOnce(&mut Self) -> T) -> T {
        let bracket = self.open_bracket();
        let outcome = walk(self);
        self.close_bracket(bracket);

        outcome
    }

    /// Open the bracket [`Certifier::scoped`] runs a walk in, marking where the scope and the call recorder stand.
    fn open_bracket(&mut self) -> Bracket {
        Bracket {
            scope: self.scope.mark(),
            // What the call recorder learned inside the bracket — an arm's refinements, a group opened for its bodies — is about the binders the bracket opened, so it retracts with them.
            calls: self.calls.mark(),
        }
    }

    /// Close a bracket [`Certifier::open_bracket`] opened: every binder and case equation opened since retracted, and what the tables read under them with them.
    fn close_bracket(&mut self, bracket: Bracket) {
        let established = self.calls.retract(bracket.calls);
        // Retracting an equation, or an arm's re-typing of a local, changes what a local-bearing term reduces to, so what was read off the scope under it goes with it; retracting what an arm established for the call recorder changes how a group typed under it closes, so the typings do. A bracket that assumed none of them leaves the tables alone — most do, and what they remembered is still true; an answer read under a binder closed here is refused by its `Prefix` instead.
        if self.scope.retract(bracket.scope) {
            self.memos.begin_equations();
        } else if established {
            self.memos.begin_sizes();
        }
    }

    /// Type `term` by `typing`, refusing where its typing is already in progress and every local it names stands at the binder it stood at where that typing began: such a typing reads the definition store and those binders alone, so one that needs itself needs itself again at every turn, and a derivation resting on its own conclusion is none. An arm that re-typed a local `term` names opened a newer binder for it, and the typing under it is another judgment.
    ///
    /// **One count tells it.** A binder standing where a typing began stands until that typing ends, and was opened before it began, so a local whose binder was opened before then stands at the binder it stood at then: the locals stand as they stood exactly where the newest binder they stand at is no newer than where the innermost typing of the term in progress began. A term naming no local stands at none, and is refused at any re-entry.
    pub(crate) fn typing_once<T>(
        &mut self,
        term: &Term,
        typing: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let innermost = self.typing.get(term).and_then(|began| began.last());
        if innermost.is_some_and(|&began| self.scope.newest_binder_named(term) <= began) {
            return Err(Error::NeedsItsOwnTyping(term.clone()));
        }

        self.typing
            .entry(term.clone())
            .or_default()
            .push(self.scope.openings());
        let typed = typing(self);
        if let Some(began) = self.typing.get_mut(term) {
            began.pop();
            if began.is_empty() {
                self.typing.remove(term);
            }
        }
        typed
    }

    /// [`Certifier::scoped`] for a walk whose refusal is not its item's last word: where `walk` is refused, what it recorded is taken back, so the certifier stands as if it had not run.
    ///
    /// A refusal ordinarily ends the item it is reached in, and what the walk recorded on the way — the calls it graded, the positions it classified, the groups it counted as not descending — is drained with the item. A rule that accepts another way after a refusal has no such end to rely on: what it accepts must be accepted as though the refused way had never been tried, which is what `documentation/design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md` asks of a rule that does not apply.
    ///
    /// **The remembered typings go with the positions**, since a hit answers for its term without the positions inside it ([`Memos::discard_typings`]).
    ///
    /// **What is not taken back is nothing a later judgment reads as the walk's.** Every other memo holds an answer that is true of its terms however the walk around them ended, records nothing, and is cleared where the scope it read moves. The budget spent is spent, which only ever refuses. What was read of the environment is filed for a walk that judged more than it had to, and adoption re-judges on more reads, never fewer.
    pub(crate) fn tried<T>(
        &mut self,
        walk: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let calls = self.calls.recorded();
        let positions = self.positions.recorded();
        let outcome = self.scoped(walk);
        if outcome.is_err() {
            self.calls.take_back(calls);
            self.positions.take_back(positions);
            self.memos.discard_typings();
        }

        outcome
    }

    /// [`Certifier::tried`] for a term no item holds: what its typing recorded taken back whatever it answers.
    pub(crate) fn aside<T>(
        &mut self,
        walk: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let calls = self.calls.recorded();
        let positions = self.positions.recorded();
        let outcome = self.scoped(walk);
        self.calls.take_back(calls);
        self.positions.take_back(positions);
        if outcome.is_err() {
            self.memos.discard_typings();
        }

        outcome
    }

    /// Restate the equations in force under an arm's solution, answering the restated ones ([`Scope::restate`](scope::Scope)). Which equations answer has changed where any was restated, so the local-bearing reducts remembered before it go.
    pub(crate) fn restate_refinements(&mut self, solutions: &[(Free, Term)]) -> Vec<(Term, Term)> {
        let calls = &self.calls;
        let restated = self
            .scope
            .restate(solutions, |name| calls.member_value(name));
        if !restated.is_empty() {
            self.memos.begin_equations();
        }

        restated
    }

    /// The case value `term` is refined to under the written spelling, innermost arm first.
    pub(crate) fn refinement_of(&self, term: &Term) -> Option<Term> {
        self.scope.refinement_of(term)
    }

    /// Whether any arm's case equation is currently assumed ([`Scope::has_refinements`]).
    pub(crate) fn has_refinements(&self) -> bool {
        self.scope.has_refinements()
    }

    /// The types of the binders currently in scope, outermost first.
    pub(crate) fn local_types(&self) -> Vec<Term> {
        self.scope.local_types()
    }

    /// The identities of the binders currently in scope, outermost first — parallel to [`Certifier::local_types`].
    pub(crate) fn local_names(&self) -> Vec<Free> {
        self.scope.local_names()
    }

    /// The type `name` was opened at, if it is a binder currently in scope.
    pub(crate) fn local_type(&self, name: &Free) -> Option<&Term> {
        self.scope.local_type(name)
    }

    /// The universe scheme the declaration `name` was generalized under, for a reference that states its instance.
    pub(crate) fn scheme_of(&self, name: &Global) -> Option<(&Term, &UniverseContext)> {
        self.reads.signature(name);
        self.globals.scheme_of(name)
    }

    /// Charge `cost` against this judgment's budget, failing when it cannot be afforded.
    pub(crate) fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        self.spend.spend(cost)
    }

    /// Enter one guarded reduction level, charging its frame when it is a new peak. See [`Spend::enter_level`].
    pub(crate) fn enter_level(&mut self) -> Result<(), ReduceError> {
        self.spend.enter_level(Cost::FRAME)
    }

    /// See [`Spend::leave_level`].
    pub(crate) fn leave_level(&mut self) {
        self.spend.leave_level();
    }

    /// See [`Spend::fresh`].
    pub(crate) fn fresh(&self, hint: Option<&str>) -> Free {
        self.spend.fresh(hint)
    }

    /// The value the declaration `name` was defined at, under its own universe parameters, noted as read: what a definition is to an analysis of its scheme, which asks what the body names and reads no level of it.
    pub(crate) fn body(&self, name: &Global) -> Option<&Term> {
        self.reads.body(name);
        self.globals.body(name)
    }

    /// What the declaration `name` unfolds to at the stated universe instance `universes`, only where the instance states its scheme whole ([`UniverseContext::stated_by`]).
    pub(crate) fn value_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.reads.body(name);
        self.globals.value_at(name, universes)
    }

    /// The sort the declaration `name`'s value inhabits at a stated universe instance, under its own parameters, where it states one ([`curios_core::Definition::value_sort`]): a read of its body, of which the sort is a fact.
    pub(crate) fn value_sort_at(&self, name: &Global, universes: &Universes) -> Option<&Term> {
        self.reads.body(name);
        self.globals.value_sort_at(name, universes)
    }

    /// Record `term` as an erased position if the type it was judged at makes it one: a term at a `Prop`-sorted type is a proof, and one at a sort is a type.
    ///
    /// Called from both `check` and `infer`, because a term's type is its type however the judgment reached it. The half is asked of the one door that remembers it ([`erased_half`]), which classifies in a reading and so records no position of its own; a classification that could not be decided is kept to surface with the drain ([`Positions::settle`]).
    pub(crate) fn record_checked(&mut self, term: &Term, type_: &Term) -> Option<usize> {
        if self.positions.suppressed() {
            return None;
        }

        // A position is read for what its term reaches, and a local's name says nothing of what it stands for: the term is recorded by value, with whether a local it names stands for something enclosing a group that does not descend — a `let`'s value, or a member of a group that does not — since the group was typed where the local was opened, not inside this term. A proof reads a local the program computes before it by its name, a value ([`Scope::recorded`]); a type reads it by value, as the checkers reduce it.
        // A head rooted at a local is found what its type makes it wherever a typing meets it, whatever half its type is, so a proof that applies it is read by every typing of it. Only a term rooted at a local can be recorded as one, so no other is recorded before its half is known.
        let rooted = local_root(term).map(|_| self.scope.recorded(term));
        if let Some(recorded) = &rooted
            && local_root(recorded).is_some()
        {
            let found = local_head(self, type_).ok();
            self.positions.found(recorded.clone(), found);
        }
        let classified = erased_half(self, type_);
        let erased = self.positions.settle(classified)?;
        let (filed, encloses_partial) = match erased {
            Erased::Proof => (
                rooted.unwrap_or_else(|| self.scope.recorded(term)),
                self.scope.names_partial_in_proof(term),
            ),
            Erased::Type => (self.scope.by_value(term), self.scope.names_partial(term)),
        };
        let position = self.positions.push(&filed, erased);
        if encloses_partial {
            self.positions.enclose_partial(position);
        }

        Some(position)
    }

    /// How many positions this item's check has recorded: where a group's check begins, for [`Certifier::close_over_group`].
    pub(crate) fn positions_recorded(&self) -> usize {
        self.positions.recorded().0
    }

    /// Each position recorded since `since` whose term names one of `members`, a group's, read as it stands outside the group ([`Positions::close_over_group`](positions::Positions::close_over_group)).
    pub(crate) fn close_over_group(
        &mut self,
        since: usize,
        members: &[Free],
        outside: Option<&[Term]>,
    ) {
        self.positions.close_over_group(since, members, outside);
    }

    /// The position recorded at `position`, where there is one, enclosed a group that does not descend.
    pub(crate) fn enclose_partial(&mut self, position: Option<usize>) {
        if let Some(index) = position {
            self.positions.enclose_partial(index);
        }
    }

    /// Take this item's recorded positions and any classification that could not be decided, leaving both empty for the next item.
    pub(crate) fn take_checked(&mut self) -> ItemPositions {
        self.positions.drain()
    }

    /// Begin a new declaration: the full budget back, the identities started over, and the term-keyed memos discarded with what was remembered beside them.
    ///
    /// The three go together and none is optional. A restored budget is what keeps one declaration's verdict off what the declarations before it spent; identities started over are what keep it off how many binders they opened; and discarding the tables a hit is *free* on is what keeps it off what they warmed. A binder still open keeps its identity, so the counter starts over past each.
    ///
    /// **Identities repeat from one declaration to the next, so nothing keyed by a term that names one may answer across the boundary.** The memos are discarded here, and the terms whose typing closed a group that does not descend with them. A group's verdict is filed under the group as it stands with its enclosing binders opened, and is read only by the check that filed it and by the item's own classification, each before the next declaration begins, so an entry of an earlier declaration is written over before anything reads it.
    pub fn restore_budget(&mut self) {
        self.spend.restore_budget();
        for name in self.scope.local_names() {
            self.spend.reserve(name.index());
        }
        self.memos.begin_declaration();
    }
}
