//! The payload each [`Subterm`] variant carries: one named type per shape, so a variant's fields are read by name at every construction and match rather than by position.
//!
//! Nothing here judges or reduces. The types are plain records with the binder discipline spelled in their field types — a [`Scope`] where one binder is bound, a [`Telescope`] where several are — and the handful of impls are the operations that discipline forces: [`RecGroup`]'s member arithmetic, [`InductArm`]'s and [`LetBinding`]'s accessors, what a [`Func`] carrying a value along an equation keeps, the types a [`Carrier`]'s cons arm binds, and the two hand-written [`TupleType`] instances that make an anonymous product compare by its fields.

use {
    crate::{
        ArgumentSite, Atom, Bound, Build, CalleeId, Free, Global, Intrinsic, Label, Labelled,
        Level, Many, Mentions, MetavarSpine, Nat, One, Quality, Scope, Shaped, Subterm, Telescope,
        Term, Traverse, Two, UniverseError, Universes, Visitor,
    },
    curios_common::{Mint, Plicity, Symbol},
    curios_num::{Integer, Natural},
    std::{
        convert::Infallible,
        fmt,
        hash::{Hash, Hasher},
        rc::Rc,
    },
};

/// A function type is its telescope: each parameter a type under its mark, the payload the result. The marks are the telescope's own ([`Telescope`]), so they are part of the type's identity with nothing beside it to keep in step. Erasure is sort-driven (a proof or a type erases), so a function type carries no runtime-multiplicity marks of its own.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct FuncType<T: Shaped = Term> {
    pub telescope: Telescope<T, T>,
}

impl<T: Shaped> FuncType<T> {
    /// The marks, one per parameter, as the telescope states them.
    pub fn plicities(&self) -> Vec<Plicity> {
        self.telescope.marks()
    }
}

/// A function literal: the parameter annotations and the body as one [`Telescope`] (each entry a parameter type under its mark, the `Done` payload the body). Plicity is part of a function's identity and calling convention: a lambda carries the marks its binders were written with (before elaboration) and the complete canonical marks of its checked type (after elaboration, once omitted hidden binders are inserted). The marks are the telescope's own, so `Eq`/`Hash` read them and two lambdas differing only in a written mark never share a remembered elaboration.
///
/// Erasure ignores the marks; its keep/drop decisions come from the checked function type and sort information.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Func<T: Shaped = Term> {
    pub telescope: Telescope<T, T>,
}

impl<T: Shaped> Func<T> {
    /// The marks, one per binder, as the telescope states them.
    pub fn plicities(&self) -> Vec<Plicity> {
        self.telescope.marks()
    }
}

impl Func {
    /// `s`, where this is the function a match on an equation is the body of, `(x, e: equality(s, x), …) => match e | refl() => … end`, whose arm names neither `x` nor `e`: `None` for any other function, `equality` being the family of equations and `fresh` a binder nothing names. No value the function answers reads `x`, which stands in types alone: a match into data in the arm states the instance it eliminates, so one on a proof whose type names `x` names `x` itself.
    pub fn kept_side(&self, equality: &Global, mut fresh: impl FnMut() -> Free) -> Option<Term> {
        let mut telescope = self.telescope.cursor();
        let side = fresh();
        telescope.entry()?;
        telescope.advance(Term::free_var(&side));
        let instance = telescope.entry()?.domain;
        let Subterm::InductType(InductType { name, indices, .. }) = &*instance else {
            return None;
        };
        let [left, right] = indices.as_slice() else {
            return None;
        };
        if name != equality || *right != Term::free_var(&side) || left.mentions_free(&side) {
            return None;
        }
        let equation = fresh();
        telescope.advance(Term::free_var(&equation));
        while telescope.entry().is_some() {
            telescope.advance(Term::free_var(&fresh()));
        }

        let body = telescope.body()?;
        let Subterm::Match(Match { head, cases, .. }) = &*body else {
            return None;
        };
        let arm = match cases {
            Cases::Induct { family, .. } if family == equality => cases.sole_arm()?.1.body().body(),
            _ => return None,
        };
        let written = *head == Term::free_var(&equation)
            && !arm.mentions_free(&side)
            && !arm.mentions_free(&equation);

        written.then(|| left.clone())
    }
}

/// One call-site argument: the term with its written `@`/`use` mark. One vector of these rather than two parallel ones, so a mark can never drift out of correspondence with its term — the pairing `Cases::Induct` arms state for their bodies, applied to the spine. Core must carry the marks (rather than `into_core` resolving them) because `into_core` is type-blind: only the elaborator, holding the head's function type, can decide which binder an `@`-argument fills.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Argument<T = Term> {
    pub term: T,
    pub plicity: Plicity,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Apply<T = Term> {
    pub head: T,
    pub arguments: Vec<Argument<T>>,
}

impl<T: Shaped> Apply<T> {
    /// The argument terms alone, in application order — the dominant read; the marks ride beside them.
    pub fn params(&self) -> impl ExactSizeIterator<Item = &T> + Clone + '_ {
        self.arguments.iter().map(|argument| &argument.term)
    }

    /// The marks alone, paralleling [`Apply::params`] by construction.
    pub fn plicities(&self) -> impl ExactSizeIterator<Item = Plicity> + Clone + '_ {
        self.arguments.iter().map(|argument| argument.plicity)
    }
}

/// A dependent product (Σ-type). Erasure is sort-driven: a proof or type-valued field is a *subset type* witness — dropped at erasure, leaving the relevant fields (and collapsing to the bare field when only one remains).
///
/// Unlike binder hints elsewhere, field labels are the target of `.label` resolution during elaboration, so they are part of the type's identity: `Eq`/`Hash` reassert them on top of the label-blind [`Telescope`] identity. Otherwise the reduction memo could hand elaboration a twin type whose labels differ, and a well-typed projection would fail to resolve.
#[derive(Debug, Clone, Eq)]
#[curios_archive::archived]
pub struct TupleType<T: Shaped = Term> {
    pub telescope: Telescope<(), T>,
}

impl<T: Shaped + PartialEq> PartialEq for TupleType<T> {
    fn eq(&self, other: &Self) -> bool {
        self.telescope == other.telescope && self.telescope.labels() == other.telescope.labels()
    }
}

impl<T: Shaped + Hash> Hash for TupleType<T> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.telescope.hash(state);
        self.telescope.labels().hash(state);
    }
}

/// A tuple: its fields, in the order of its type's telescope. A tuple written with labels is a form of the lowered term's, which elaboration rebuilds as this.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Tuple<T = Term> {
    pub fields: Vec<T>,
}

/// A projection's field: a slot of the head's field telescope, said with what the head is a value of. A tuple's slot stands alone, and a structure's names the structure, which both checkers hold to the head's type. A projection so says which field it reads to a reader of the term alone, who asks its head's type of nobody: a hidden field's label, a plain field's place among the plain ones.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Field {
    /// A slot of a tuple's type.
    Tuple(usize),
    /// A slot of the fields the structure named declares.
    Struct(Global, usize),
}

impl Field {
    /// The slot the projection reads, whatever it is a slot of.
    pub fn slot(&self) -> usize {
        match self {
            Field::Tuple(index) | Field::Struct(_, index) => *index,
        }
    }

    /// The slot `index` of what this one is a slot of: how a field before this one is read off the same value.
    pub(crate) fn beside(&self, index: usize) -> Field {
        match self {
            Field::Tuple(_) => Field::Tuple(index),
            Field::Struct(structure, _) => Field::Struct(*structure, index),
        }
    }
}

/// A projection out of a tuple or a structure's value, of a slot ([`Field`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Proj<T = Term> {
    pub head: T,
    pub field: Field,
}

/// An inductive type as an intrinsic normal form. Built inside the automatically-generated type-constructor function's body. Users never write one directly — they write `Result(E, A)` and the type-constructor function reduces to this. Two `InductType`s are convertible iff same `name` and pointwise-convertible `params` and `indices`.
///
/// `params` are uniform across constructors; `indices` are the per-case constrained binders — each constructor's registry terminal states its own index expressions. The split lives here, in the registry, and in the type-constructor function, which takes the two in separate calls where a family has both: a use site writes `Vec(Bytes)(3)`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct InductType<T = Term> {
    pub name: Global,
    pub universes: Universes,
    pub params: Vec<T>,
    pub indices: Vec<T>,
}

/// A constructor application as an intrinsic normal form. Built inside the automatically-generated value-constructor function's body. Users never write one directly — they write `Result/success(value)` and the constructor function reduces to this.
///
/// `name` and `params` are recoverable from the term's inferred type; they are stored redundantly on purpose, so `convert` stays purely structural (no context lookups mid-comparison).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Variant<T = Term> {
    pub name: Global,
    pub universes: Universes,
    pub params: Vec<T>,
    pub tag: Atom,
    pub payload: Vec<T>,
}

/// A struct type as an intrinsic normal form (cf. [`InductType`], no indices). Built inside the generated type-former's body; users write `Pair(A, B)` and the former reduces to this. Convertible iff same `name` and pointwise-convertible `params`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct StructType<T = Term> {
    pub name: Global,
    pub universes: Universes,
    pub params: Vec<T>,
}

/// A struct value as an intrinsic normal form (cf. [`Variant`], no tag): every slot of the field telescope in order, a hidden one included, which is what elaboration rebuilds a literal as and what the compiler builds whole. `name`/`params` are recoverable from the inferred type but stored redundantly so `convert` stays purely structural. Elaborated, it is read as the literal written in full, each field under its slot's mark, so it is elaborated again unchanged.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Struct<T = Term> {
    pub name: Global,
    pub universes: Universes,
    pub params: Vec<T>,
    pub fields: Vec<T>,
}

/// The unified eliminator: every match form shares a scrutinee and a goal and differs only in its [`Cases`] payload.
///
/// The **goal** is what the arms inhabit: the expected type as it stood in the enclosing context, stated once there and inhabited by each arm under that case's specialization — the scrutinee standing for the case's value and each variable index for the case's target ([`goal_at`]). A hypothesis whose type mentions the scrutinee therefore follows it into each arm with no convoy. Elaboration takes the goal from the expected type in a checked position, and in an inferred one from a fresh metavariable the arms solve, so no match states a result beyond the goal's own spelling. A variable scrutinee is substituted for. Over an expression — written so, or reached by substitution, a `let` value into its tail or an argument into a body — the goal's syntactic occurrences of that expression stand for the case instead: the with-abstraction reading, a fixed operation on the spelling rather than a case equation the reducer may or may not meet, with an occurrence the spelling does not show left to the arm's case equation (see `documentation/design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md`).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Match<T: Shaped = Term> {
    pub head: T,
    pub goal: T,
    pub cases: Cases<T>,
}

/// What one case substitutes in a goal: each *variable* actual index for its target, and a variable scrutinee for the case's value. A repeated index variable takes its first target, exactly as an abstraction label binds it once; an expression index or scrutinee has nothing to substitute and is absent. It states the goal and nothing else: the locals an arm re-types are the ones its case's whole solution reaches, which both checkers compute with `curios_rules::retyped` — this set is narrower, and holds even for a case whose index equations clash, where the solution is empty.
pub fn case_substitution<'a>(
    head: &'a Term,
    actual_indices: &'a [Term],
    case_indices: &'a [Term],
    case_value: &'a Term,
) -> Vec<(&'a Free, &'a Term)> {
    let mut substitution: Vec<(&Free, &Term)> = Vec::new();
    for (actual, target) in actual_indices.iter().zip(case_indices) {
        if let Subterm::Var(var) = &**actual
            && let Some(name) = var.as_free()
            && !substitution.iter().any(|(bound, _)| *bound == name)
        {
            substitution.push((name, target));
        }
    }
    if let Subterm::Var(var) = &**head
        && let Some(name) = var.as_free()
        && !substitution.iter().any(|(bound, _)| *bound == name)
    {
        substitution.push((name, case_value));
    }
    substitution
}

/// The goal of a match on `head` at one case: the scrutinee standing for the case's value and each variable actual index for its target. A variable scrutinee is substituted for; an expression scrutinee has its syntactic occurrences in the goal replaced by the value, which is what a substitution into the variable form leaves behind and what with-abstraction reads. A repeated index variable takes its first target, exactly as an abstraction label binds it once; a non-variable index has nothing to substitute and the goal keeps its spelling there.
pub fn goal_at(
    goal: &Term,
    head: &Term,
    actual_indices: &[Term],
    case_indices: &[Term],
    case_value: &Term,
) -> Term {
    let substitution = case_substitution(head, actual_indices, case_indices, case_value);
    let binders = substitution
        .iter()
        .map(|(name, _)| *name)
        .collect::<Vec<_>>();
    let values = substitution
        .iter()
        .map(|(_, value)| *value)
        .collect::<Vec<_>>();
    let goal = match &**head {
        Subterm::Var(var) if var.as_free().is_some() => goal.clone(),
        _ => goal.replace_term(head, case_value),
    };

    Scope::close(Many(binders.len()), &binders, goal).open(&values)
}

/// One enumerated arm of a [`Cases::Induct`]: the arm body closed over its payload binders, plus a plicity vector paralleling those binders one mark per slot. `plicities.len()` equals `body.arity()`. Before elaboration the marks are the written constructor-pattern plicities; after elaboration they are the constructor's canonical payload plicities. Reduction, erasure and conversion open the body positionally and never read the marks; the certifier holds them to the payload's where it types the arm. Kept beside the body (rather than in a second map) and sealed at the crate boundary behind [`InductArm::new`], so the two can never drift apart.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct InductArm<T: Shaped = Term> {
    body: Scope<Many, T, T::Place>,
    plicities: Vec<Plicity>,
}

impl<T: Shaped> InductArm<T> {
    /// The one construction door outside this crate: one mark per payload binder, asserted here rather than at every use.
    pub fn new(body: Scope<Many, T, T::Place>, plicities: Vec<Plicity>) -> Self {
        assert_eq!(
            plicities.len(),
            body.arity(),
            "an arm marks each of its payload binders"
        );
        Self { body, plicities }
    }

    /// The arm body, closed over its payload binders.
    pub fn body(&self) -> &Scope<Many, T, T::Place> {
        &self.body
    }

    /// The marks, one per payload binder by construction.
    pub fn plicities(&self) -> &[Plicity] {
        &self.plicities
    }

    /// The arm's payload arity — equal to `plicities.len()`.
    pub fn arity(&self) -> usize {
        self.body.arity()
    }

    /// Open the arm body at its payload binders, positionally (plicity is not consulted by reduction or erasure).
    pub fn open(&self, args: &[&T]) -> T {
        self.body.open(args)
    }

    /// The arm body's free-variable reach, past its payload binders.
    pub(crate) fn reach(&self) -> usize {
        self.body.reach()
    }

    /// The arm's payload binder hints, in order.
    pub fn hint_iter(&self) -> impl Iterator<Item = Option<&'static str>> {
        self.body.hint_iter()
    }

    /// What the arm's scope remembers of its payload binders, in order.
    pub fn label_iter(&self) -> impl Iterator<Item = Option<&Label<T::Place>>> {
        self.body.label_iter()
    }

    /// Rebuild the arm with its whole body scope replaced, preserving the plicity vector (the traversal-side reconstruction helper): the body may hold another term, as a walk into one rebuilds it.
    pub fn with_body<U: Shaped>(&self, body: Scope<Many, U, U::Place>) -> InductArm<U> {
        InductArm {
            body,
            plicities: self.plicities.clone(),
        }
    }
}

/// The arm payload of a [`Match`] — the only part that differs between the elimination forms (the scrutinee and goal live on `Match` itself). Which variant a match carries decides both its reduction rule and how it is erased.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Cases<T: Shaped = Term> {
    /// Dependent elimination of `Bool`: a false arm and a true arm.
    Bool { false_case: T, true_case: T },
    /// Sparse dispatch on a scalar's values: an arm for each of its [`Keys`], and the catch-all every other value takes.
    Switch { keys: Keys<T>, default: T },
    /// The intrinsic eliminator of a nominal inductive: one arm per constructor, each arm's arity equal to that constructor's payload arity. `default` is the optional catch-all arm (`| _ =>`, mirroring [`Cases::Switch`]'s): present iff the surface match ended in a bare `_`. It binds nothing and stands in for every constructor tag absent from `cases`; `None` means the arms structurally cover every constructor (a true elimination). The enumerated arms are checked at their own case target indices and the default at the scrutinee's actual ones, so a catch-all is legal on an indexed family too.
    Induct {
        /// The family the scrutinee is a value of, whose declaration states each arm's payload: what a reading with no types reads a constructor's proofs and the family's sort and indices off. The certifier holds it to the scrutinee's type.
        family: Global,
        /// The enumerated arms, in the owning inductive's *declaration order* — the same order `InductDecl::constructor_order` reports, which is what makes this a canonical form: two matches whose arms are written in different source order elaborate to the same sequence, so arm order never enters term identity. Elaboration establishes that by building the arms from `constructor_order` rather than from the written order (`elaborate_induct_match`). A subsequence is legal — an arm may be absent under a `default`, or where index inversion prunes it.
        cases: Vec<(Atom, InductArm<T>)>,
        default: Option<T>,
        /// The instance of the family the scrutinee stands at, where the match states it: what a match with one arm over a proposition fires on ([`Cases::sole_arm`]), its payload read off this instance's indices and never off what a binder is assumed at. It is part of the term, so a substitution that moves the scrutinee's type moves the match with it, and what is remembered of the one is not read of the other. The elaborator states it where that rule can speak, a proposition whose one constructor's payload its index targets pin, and nowhere else; a match that states none is reduced by its scrutinee's value alone.
        stated: Option<T>,
    },
    /// A case split on a native free-monoid intrinsic (`Nat`/`List`/`Bytes`): the `carrier` selects the intrinsic and carries both its parameters (`List`'s element type) and its two arms — an identity arm plus a cons arm binding the head generator (absent for `Nat`, whose unary generator carries no payload) and the tail.
    FreeMonoid { carrier: Carrier<T> },
}

impl<T: Shaped> Cases<T> {
    /// The one arm of a match that has no other and no catch-all beside it, with its constructor: the match a scrutinee's type decides, since no value of it is another case. `None` for every other match.
    pub fn sole_arm(&self) -> Option<(&Atom, &InductArm<T>)> {
        let Cases::Induct {
            cases,
            default: None,
            ..
        } = self
        else {
            return None;
        };
        let [(tag, arm)] = cases.as_slice() else {
            return None;
        };

        Some((tag, arm))
    }

    /// The instance a match states that it eliminates ([`Cases::Induct`]'s `stated`), where it states one.
    pub fn stated(&self) -> Option<&T> {
        match self {
            Cases::Induct { stated, .. } => stated.as_ref(),
            _ => None,
        }
    }
}

impl Cases {
    /// The body of a match that reads nothing of its scrutinee: its [sole arm](Self::sole_arm), naming none of its payload. `None` for every other match.
    ///
    /// On a closed term such a match that states the proposition it eliminates ([`Cases::stated`]) is its arm's body with the scrutinee unevaluated, which is how a cast along a proof runs none of the proof.
    pub fn unread(&self) -> Option<Term> {
        let (_, arm) = self.sole_arm()?;
        if (0..arm.arity()).any(|index| arm.body.uses(index)) {
            return None;
        }

        // No binder is named, so what the arm is opened at is read by nothing.
        let unread = Term::prop();
        Some(arm.open(&vec![&unread; arm.arity()]))
    }
}

/// The keys a [`Cases::Switch`] dispatches on, each with its arm, by the carrier they are values of — a natural's, an integer's or a byte's — so a dispatch has one form over every carrier and each carrier's keys are of its own type.
///
/// **A natural's key is a [`Natural`], not the erased carrier's `u32`.** `Nat` is unbounded here and a key narrows at the erase boundary, which *refuses* one no branch table indexes rather than wrapping it — see [Nat and Int are an i31 until they outgrow it](../../../documentation/design/arithmetic/nat-and-int-are-an-i31-until-they-outgrow-it.md). A `u32` here would write `curios-anf`'s width into the representation a proof is stated over, three stages above the boundary that owns it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Keys<T = Term> {
    Nat(Keyed<Natural, T>),
    Int(Keyed<Integer, T>),
    Byte(Keyed<u8, T>),
}

impl<T: Shaped> Keys<T> {
    /// The arms, in the order of their keys.
    pub fn bodies(&self) -> impl Iterator<Item = &T> {
        self.naturals()
            .iter()
            .map(|(_, arm)| arm)
            .chain(self.integers().iter().map(|(_, arm)| arm))
            .chain(self.bytes().iter().map(|(_, arm)| arm))
    }

    /// A natural's arms, and none for another carrier's keys: with [`Keys::integers`], one walk over every carrier's arms, with no iterator boxed.
    fn naturals(&self) -> &[(Natural, T)] {
        match self {
            Keys::Nat(keyed) => &keyed.arms,
            Keys::Int(_) | Keys::Byte(_) => &[],
        }
    }

    /// An integer's arms, and none for another carrier's keys.
    fn integers(&self) -> &[(Integer, T)] {
        match self {
            Keys::Int(keyed) => &keyed.arms,
            Keys::Nat(_) | Keys::Byte(_) => &[],
        }
    }

    /// A byte's arms, and none for another carrier's keys.
    fn bytes(&self) -> &[(u8, T)] {
        match self {
            Keys::Byte(keyed) => &keyed.arms,
            Keys::Nat(_) | Keys::Int(_) => &[],
        }
    }

    /// Whether the keys are a natural's with `0` among them, which rules zero out of the catch-all.
    pub fn names_zero(&self) -> bool {
        match self {
            Keys::Nat(keyed) => keyed.arms.iter().any(|(key, _)| key.is_zero()),
            Keys::Int(_) | Keys::Byte(_) => false,
        }
    }

    /// The same keys over the arms `arm` rebuilds, each from its own.
    pub fn map<U>(&self, mut arm: impl FnMut(&T) -> U) -> Keys<U> {
        let Ok(keys) = self.try_map(|body| Ok::<_, Infallible>(arm(body)));

        keys
    }

    /// The same keys over the arms `arm` rebuilds, each from its own, or the first refusal.
    pub fn try_map<U, E>(&self, mut arm: impl FnMut(&T) -> Result<U, E>) -> Result<Keys<U>, E> {
        Ok(match self {
            Keys::Nat(keyed) => Keys::Nat(keyed.try_map(|_, body| arm(body))?),
            Keys::Int(keyed) => Keys::Int(keyed.try_map(|_, body| arm(body))?),
            Keys::Byte(keyed) => Keys::Byte(keyed.try_map(|_, body| arm(body))?),
        })
    }

    /// The same keys over the arms `arm` rebuilds, each from its key's literal and its own ([`Keys::literals`]).
    pub fn map_at<U>(&self, mut arm: impl FnMut(Term, &T) -> U) -> Keys<U> {
        let Ok(keys) = self.try_map_at(|literal, body| Ok::<_, Infallible>(arm(literal, body)));

        keys
    }

    /// The same keys over the arms `arm` rebuilds, each from its key's literal and its own, or the first refusal.
    pub fn try_map_at<U, E>(
        &self,
        mut arm: impl FnMut(Term, &T) -> Result<U, E>,
    ) -> Result<Keys<U>, E> {
        Ok(match self {
            Keys::Nat(keyed) => Keys::Nat(keyed.try_map(|key, body| arm(natural(key), body))?),
            Keys::Int(keyed) => Keys::Int(keyed.try_map(|key, body| arm(integer(key), body))?),
            Keys::Byte(keyed) => Keys::Byte(keyed.try_map(|key, body| arm(byte(*key), body))?),
        })
    }
}

impl Keys {
    /// The type the keys are values of, which the scrutinee is.
    pub fn carrier(&self) -> Term {
        match self {
            Keys::Nat(_) => Term::intrinsic(Intrinsic::NatType),
            Keys::Int(_) => Term::intrinsic(Intrinsic::IntType),
            Keys::Byte(_) => Term::intrinsic(Intrinsic::ByteType),
        }
    }

    /// Each key as the literal it is, beside its arm, in key order: the value an arm is typed at.
    pub fn literals(&self) -> impl Iterator<Item = (Term, &Term)> {
        self.naturals()
            .iter()
            .map(|(key, arm)| (natural(key), arm))
            .chain(self.integers().iter().map(|(key, arm)| (integer(key), arm)))
            .chain(self.bytes().iter().map(|(key, arm)| (byte(*key), arm)))
    }
}

/// A switch's arms under their keys: one key at least, strictly ascending, which [`Keyed::new`] establishes and a rebuild keeps, since it replaces arms and never keys. Ascending keys make term identity independent of the order arms were written in, and a switch of no key, which no match builds, is unrepresentable.
///
/// A sequence rather than a `BTreeMap`, for the reason [`Cases::Induct`]'s arms are one: this type is archived, and `Natural`'s archived form is its little-endian bytes, whose collation is not its numeric order.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Keyed<K, T = Term> {
    arms: Vec<(K, T)>,
}

impl<K: Ord, T: Shaped> Keyed<K, T> {
    /// `arms` under their keys, where they are one at least and strictly ascending, and `None` otherwise.
    pub fn new(arms: Vec<(K, T)>) -> Option<Self> {
        let ascending = arms.windows(2).all(|pair| pair[0].0 < pair[1].0);

        (!arms.is_empty() && ascending).then_some(Self { arms })
    }
}

impl<K: Clone, T: Shaped> Keyed<K, T> {
    /// Each key beside its arm, ascending.
    pub fn arms(&self) -> &[(K, T)] {
        &self.arms
    }

    fn try_map<U, E>(&self, mut arm: impl FnMut(&K, &T) -> Result<U, E>) -> Result<Keyed<K, U>, E> {
        Ok(Keyed {
            arms: self
                .arms
                .iter()
                .map(|(key, body)| Ok((key.clone(), arm(key, body)?)))
                .collect::<Result<_, E>>()?,
        })
    }
}

/// A natural's key as the literal it is.
fn natural(key: &Natural) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(key.clone())))
}

/// An integer's key as the literal it is.
fn integer(key: &Integer) -> Term {
    Term::intrinsic(Intrinsic::Int(key.clone()))
}

/// A byte's key as the literal it is.
fn byte(key: u8) -> Term {
    Term::intrinsic(Intrinsic::Byte(key))
}

/// The native free-monoid intrinsic a `Cases::FreeMonoid` eliminates, with its type parameters and its two arms: a case split, which peels one generator and binds what the peel leaves. `Nat` is the free monoid on one (payload-less) generator; `Bytes` carries none; `List` carries its element type. Each variant pairs an identity arm (`empty_case`) with a cons arm whose arity is fixed by the carrier — `Scope<One>` for `Nat` (the predecessor), `Scope<Two>` for `Bytes`/`List` (head, tail). A recursion over the carrier is a call on what the peel left, which totality grades.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum Carrier<T: Shaped = Term> {
    Nat {
        empty_case: T,
        cons_case: Scope<One, T, T::Place>,
    },
    Bytes {
        empty_case: T,
        cons_case: Scope<Two, T, T::Place>,
    },
    List {
        elem: T,
        empty_case: T,
        cons_case: Scope<Two, T, T::Place>,
    },
}

impl Carrier {
    /// The types a cons arm's binders are opened at, in order: the predecessor for `Nat`, and the peeled generator and then the tail for a packed sequence and for a list. The tail is the last.
    pub fn cons_domains(&self) -> Vec<Term> {
        match self {
            Carrier::Nat { .. } => vec![Term::intrinsic(Intrinsic::NatType)],
            Carrier::Bytes { .. } => vec![
                Term::intrinsic(Intrinsic::ByteType),
                Term::intrinsic(Intrinsic::BytesType),
            ],
            Carrier::List { elem, .. } => vec![
                elem.clone(),
                Term::intrinsic(Intrinsic::ListType(elem.clone())),
            ],
        }
    }
}

/// A straight-line block of `let` bindings: `bindings` in written order, then a `tail` continuation in scope of all of them. Binding `i` is stored under the `i` binders before it — its `type_` and `value` may reference bindings `0..i` but never binding `i` itself; a `let` is non-recursive, only a declaration naming itself. A whole run of source `let`s is one `Let`, not a nest, so every walk over it (`traverse`/`reach`/`reduce`/ `erase`/`elaborate`) is a loop over `bindings` rather than one native stack frame per binding — which is what keeps a long local `let` sequence from overflowing the stack.
///
/// The tail binds one binder per binding, held by [`Let::new`], the one construction door: every builder closes the tail over the binders it builds the bindings from and every rebuild keeps both counts, so a tail counted otherwise is a defect of whatever built it, stopped there rather than carried to a reader that opens the tail over one value per binding.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Let<T: Shaped = Term> {
    bindings: Vec<LetBinding<T>>,
    tail: Scope<Many, T, T::Place>,
}

impl<T: Shaped> Let<T> {
    /// The block of `bindings` and `tail`, whose binders are one per binding.
    pub fn new(bindings: Vec<LetBinding<T>>, tail: Scope<Many, T, T::Place>) -> Self {
        assert_eq!(
            tail.arity(),
            bindings.len(),
            "a block's tail binds one binder per binding"
        );
        Self { bindings, tail }
    }

    pub fn bindings(&self) -> &[LetBinding<T>] {
        &self.bindings
    }

    /// The continuation, closed over one binder per binding.
    pub fn tail(&self) -> &Scope<Many, T, T::Place> {
        &self.tail
    }

    pub fn into_parts(self) -> (Vec<LetBinding<T>>, Scope<Many, T, T::Place>) {
        (self.bindings, self.tail)
    }
}

/// One non-recursive local binding: its declared type and its value.
///
/// A local binding is monomorphic. Universe polymorphism is a property of *declarations*, which are frozen into the prelude archive and re-instantiated by later programs; a local binding has no such use sites, and cumulativity admits the uses a local scheme would serve — for `let id : (@A : Type, A) -> A` applied to both `Prop` and `Type 0`, a single `A : Type 1` accepts both, and the level order is linear so a sup always exists.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct LetBinding<T = Term> {
    type_: T,
    value: T,
}

impl<T: Shaped> LetBinding<T> {
    pub fn new(type_: T, value: T) -> Self {
        Self { type_, value }
    }

    pub fn type_(&self) -> &T {
        &self.type_
    }

    pub fn value(&self) -> &T {
        &self.value
    }

    pub(super) fn into_parts(self) -> (T, T) {
        (self.type_, self.value)
    }
}

/// One member of a recursive group as the knot stores it. Each scope is closed over the whole group, so any member may reference any other.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct RecMemberScopes<T: Shaped = Term> {
    pub type_: Scope<Many, T, T::Place>,
    pub body: Scope<Many, T, T::Place>,
    /// The member's **inhabitant**: a value at `type_`, written where the recursion is not shown to end, as a function literal over the carriers of effects the value rests on, often none. A claim as the rest of the member is, which the certifier types; no reduction takes it and nothing runs it.
    pub inhabitant: Option<Scope<Many, T, T::Place>>,
}

impl<T: Shaped> RecMemberScopes<T> {
    /// Every scope the member holds, its type first, then its body, then the inhabitant it states.
    ///
    /// **What every question of what a member holds is asked over**, so a part it comes to hold is answered for by each of them: a digest, a comparison or a walk that named the parts it reads would pass over a new one.
    pub fn scopes(&self) -> impl Iterator<Item = &Scope<Many, T, T::Place>> {
        [&self.type_, &self.body]
            .into_iter()
            .chain(&self.inhabitant)
    }
}

/// One member of a recursive group as it is built: the label the group binds it by, its type and its body, each read in a scope that binds every member's label ([`RecGroup::closing`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RecMember<N, T = Term> {
    pub label: N,
    pub type_: T,
    pub body: T,
}

/// The shared knot of a mutually-recursive group. Every member type and body is scoped over the full group. `Rc` sharing is an implementation detail; equality and hashing remain structural through the scoped items.
///
/// **A group binds no universe.** Its members' level and quality parameters are the enclosing declaration's, positionally, so an instance of that declaration substitutes them with every other level it binds and every reader of a member reads one thing. A group that bound its own would be a second reading of the same index — the one the certifier admitted Hurkens' paradox through, `xboard/archive/formation/2026_11_02_a_group_met_as_a_bare_projection_is_checked_under_the_enclosing_declarations_constraints_and_read_under_the_readers/` — since a scope walk shadows what a positional reader substitutes. `check_group` therefore checks a member's terms as written, under the constraints the declaration holding the group assumed.
///
/// **A group states nothing of whether it ends.** That is each checker's answer, read off the calls its members make, and a member unfolds only where the checker found it to: one that does not is held under its name with nothing to unfold to. An inhabitant beside a member ([`RecMemberScopes::inhabitant`]) is no such statement: it is a value of the member's type, whichever the answer.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct RecGroup<T: Shaped = Term> {
    members: Rc<Vec<RecMemberScopes<T>>>,
}

impl<T: Shaped> RecGroup<T> {
    /// A group of `members`, every type and body closed over every member's label in order.
    ///
    /// **The door, and why there is one.** A member scope's arity is a fact about the members the group holds, and `member_type` and `member_body` open a scope over one term per member. Taking the binders here makes the arity *be* the member count rather than a second number to agree with, so the disagreement cannot be written; the traversals that rebuild a group in place go through `RecGroup::from_scopes`, which holds them to it.
    pub fn closing<N: Labelled<T::Place>>(members: Vec<RecMember<N, T>>) -> Self {
        let labels = members
            .iter()
            .map(|member| &member.label)
            .collect::<Vec<_>>();
        let arity = Many(labels.len());

        Self {
            members: Rc::new(
                members
                    .iter()
                    .map(|member| RecMemberScopes {
                        type_: Scope::close(arity, &labels, member.type_.clone()),
                        body: Scope::close(arity, &labels, member.body.clone()),
                        inhabitant: None,
                    })
                    .collect(),
            ),
        }
    }

    /// A group of scopes already closed, each binding one binder per member: what the traversals that rebuild a group in place hand back, which preserve every arity because they reopen nothing.
    pub(crate) fn from_scopes(items: Vec<RecMemberScopes<T>>) -> Self {
        assert!(
            items
                .iter()
                .flat_map(RecMemberScopes::scopes)
                .all(|scope| scope.arity() == items.len()),
            "a group's member scopes bind one binder per member"
        );
        Self {
            members: Rc::new(items),
        }
    }

    /// [`RecGroup::map_members`] where the rewrite can fail. Every arity is preserved for the same reason: each scope is rebuilt in place and none is reopened.
    pub fn try_map_members<E>(&self, mut map: impl FnMut(&T) -> Result<T, E>) -> Result<Self, E> {
        Ok(Self {
            members: Rc::new(
                self.iter()
                    .map(|member| {
                        Ok(RecMemberScopes {
                            type_: member.type_.try_map_body(&mut map)?,
                            body: member.body.try_map_body(&mut map)?,
                            inhabitant: member
                                .inhabitant
                                .as_ref()
                                .map(|inhabitant| inhabitant.try_map_body(&mut map))
                                .transpose()?,
                        })
                    })
                    .collect::<Result<_, E>>()?,
            ),
        })
    }

    /// This group with every member's closed scopes rewritten in place.
    ///
    /// The bodies stay closed throughout. Terms under a scope carry loose de Bruijn indices, and two structurally identical such terms — indices included — denote the same thing at the same depth, so canonicalizing them together is sound without opening.
    pub fn map_members<U: Shaped>(&self, mut map: impl FnMut(&T) -> U) -> RecGroup<U>
    where
        U::Place: From<T::Place>,
    {
        RecGroup::from_scopes(
            self.iter()
                .map(|member| RecMemberScopes {
                    type_: member.type_.map_body(&mut map),
                    body: member.body.map_body(&mut map),
                    inhabitant: member
                        .inhabitant
                        .as_ref()
                        .map(|inhabitant| inhabitant.map_body(&mut map)),
                })
                .collect(),
        )
    }

    /// This group with what each member states as its inhabitant, one entry a member, each closed over every member's label in `labels` as [`RecGroup::closing`] closes a body.
    pub fn with_inhabitants<N: Labelled<T::Place>>(
        &self,
        labels: &[N],
        inhabitants: Vec<Option<T>>,
    ) -> Self {
        assert_eq!(
            inhabitants.len(),
            self.length(),
            "a group states an inhabitant or none for each member"
        );
        let labels = labels.iter().collect::<Vec<_>>();
        let arity = Many(labels.len());

        Self::from_scopes(
            self.iter()
                .zip(inhabitants)
                .map(|(member, inhabitant)| RecMemberScopes {
                    inhabitant: inhabitant
                        .map(|inhabitant| Scope::close(arity, &labels, inhabitant)),
                    ..member.clone()
                })
                .collect(),
        )
    }

    pub fn iter(&self) -> impl ExactSizeIterator<Item = &RecMemberScopes<T>> + Clone {
        self.members.iter()
    }

    pub fn length(&self) -> usize {
        self.iter().len()
    }
}

impl<T: Shaped, U: Shaped> Traverse<T, U> for RecGroup<T>
where
    T: Traverse<T, U, Into = U>,
{
    type Into = RecGroup<U>;

    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> RecGroup<U> {
        // No universe scope is entered: a member's level and quality parameters are the enclosing declaration's, so a walk that substitutes the declaration's parameters substitutes a member's with them. Entering one here would shadow exactly what every positional reader of a member reads.
        RecGroup::from_scopes(
            self.iter()
                .map(|member| RecMemberScopes {
                    type_: visit.scope(&member.type_),
                    body: visit.scope(&member.body),
                    inhabitant: member
                        .inhabitant
                        .as_ref()
                        .map(|inhabitant| visit.scope(inhabitant)),
                })
                .collect(),
        )
    }
}

// A group instantiates and shifts as the item it stands in does, so a walk that needs its members under the binders entered reads them off the group itself.
impl<T: Shaped> Bound<T> for RecGroup<T> {
    fn any_term(&self, pred: &mut dyn FnMut(&T) -> bool) -> bool {
        self.iter()
            .flat_map(RecMemberScopes::scopes)
            .any(|scope| scope.any_term(pred))
    }

    fn reach(&self) -> usize {
        self.iter()
            .flat_map(RecMemberScopes::scopes)
            .map(Bound::reach)
            .max()
            .unwrap_or(0)
    }

    fn mentions(&self) -> Mentions {
        Mentions::union(
            self.iter()
                .flat_map(RecMemberScopes::scopes)
                .map(Bound::mentions),
        )
    }

    fn has_metavar(&self) -> bool {
        self.iter()
            .flat_map(RecMemberScopes::scopes)
            .any(Bound::has_metavar)
    }

    fn has_universe_meta(&self) -> bool {
        self.iter()
            .flat_map(RecMemberScopes::scopes)
            .any(Bound::has_universe_meta)
    }
}

/// Provenance of an inserted witness argument: the applied function (`func`) had no `use`-argument for a witness slot at some call site, so the elaborator filled the slot with a fresh metavariable and registered a resolution goal for it. An occurrence still unsolved at zonk reports as a missing witness (naming the goal type from the birth record) rather than an uninferred implicit.
///
/// A `use` slot has no name, so `role` is what the slot is to its callee, and `None` where nothing states one: an identity a report words where its reader stands, as it spells `func`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WitnessOrigin {
    pub func: CalleeId,
    pub role: Option<WitnessRole>,
}

/// What a witness slot is to its callee ([`WitnessOrigin::role`]), as a report names it: `its 2nd 'use' premise`, `its '/std/ops/Eql' superclass`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum WitnessRole {
    /// The callee's `use` premise at this position among them, from zero.
    Premise(usize),
    /// The callee's `use` premise at this position among them, from zero, where it is what lets the call take a written argument: a later plain parameter's type names what the premise is about, so the goal stands at that argument, which a report names it by.
    Argument(usize),
    /// A record literal's anonymous superclass slot, by the concept it edges to.
    Superclass(Global),
    /// The method an operator's witness implements, by the concept's field.
    Implementation(Symbol),
    /// A derived body's call for a payload of a constructor, or a field of a structure: its label where it has one and its position among the plain ones from one, with the premise the witness's telescope lacks where the payload's type is one of its variables.
    Payload {
        label: Option<Symbol>,
        ordinal: usize,
        premise: Option<Rc<WantedPremise>>,
    },
    /// A derived body's read of a witness of its key that is neither a premise nor a superclass of the concept derived, by the method it reads, a concept's field: what a derived `Cmp` reads of its key's `Ord`.
    Read { concept: Global, field: Symbol },
}

impl WitnessRole {
    /// The terms this role states: the variable a wanted premise is at.
    pub fn terms(&self) -> impl Iterator<Item = &Term> {
        match self {
            Self::Payload {
                premise: Some(premise),
                ..
            } => Some(&premise.variable),
            _ => None,
        }
        .into_iter()
    }
}

/// A `use` premise a derived witness's telescope lacks: the concept, at the variable of the telescope a payload's type is.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct WantedPremise {
    pub concept: Global,
    pub variable: Term,
}

/// Provenance of a metavariable — which mechanism minted it, deciding both how zonk reports it unsolved and what an elaboration site may do with it. An unsolved `Implicit`/`Witness` survivor names the slot it filled — by its binder, or by its role to the callee — an unsolved `Domain` the lambda parameter whose type was never determined, and an unsolved `Hole` is a bare "cannot infer", while a `Goal` is reported unconditionally.
///
/// **A site may special-case a `Hole`; a `Goal` always takes the general path.** Inferring a binding over an elided annotation, solving a match's goal from its arms, refusing a lambda whose domain nothing pins — each of those is a decision about a *silent* hole, and one matching any bare metavariable would discard a written `?` in those positions unelaborated and compile the program with a goal in it. [`Metavar::is_hole`] is the one predicate those sites ask, so the rule is stated in the type rather than re-derived per site.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum MetavarOrigin {
    /// A silent inference hole: an elided annotation, lambda domain or element type, opened where the attempt that reads it begins ([`Build::hole`]), or an elaborator placeholder with no provenance of its own — the goal of a match nothing expects a type of, a parked problem's stand-in, a recursive group's slot, the type a goal in synthesis position stands over. Its solution is spliced without comment; unsolved, it is the bare "cannot infer".
    Hole,
    /// A settle-synthesized lambda's unannotated domain, named by its binder where it has a name: minted when a lambda whose expectation never gained structure is synthesized at a settle tier, replacing the silent hole (which is solved with it). Solved — by the body, or by whatever the settled type later unifies with — it splices silently like a hole; unsolved, zonk reports the parameter whose type was never determined, by name where it has one.
    Domain(Option<String>),
    /// An inserted implicit argument: the applied callee had no `@`-argument for an implicit slot at some call site, so the elaborator filled it with a fresh metavariable, named by the slot it fills.
    Implicit(ArgumentSite),
    Witness(WitnessOrigin),
    /// What a derived law asks of the operation its key resolves, which the procedure that proves a bound answers where the goal is born: the derivation writes no proof of it, and a refusal is the derivation's own.
    Law(Rc<LawOrigin>),
    /// A written goal `?`, opened as a hole is ([`Build::goal`]): the user asked what elaboration determines here, so zonk errors with the goal's scope, type, and solution — solved or not — instead of splicing.
    Goal,
}

/// A derived law's question ([`MetavarOrigin::Law`]): the concept derived, the key it is derived at, and what is asked.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct LawOrigin {
    pub concept: Global,
    pub key: Term,
    /// The concept of the operation the law is of.
    pub of: Global,
    pub asked: LawAsked,
}

/// What a derived law asks, each constructor or structure and each part named as a refusal of the derivation names it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub enum LawAsked {
    /// That two values the operation holds equal compare equal part by part: `parts` in the order they are compared, the leftmost innermost.
    Parts { of: String, parts: Vec<String> },
    /// That the operation holds no value of the one constructor equal to one of the other.
    Apart { one: String, other: String },
    /// That the operation holds a value equal to itself.
    Itself { of: String },
}

/// A metavariable's identity: a dense index into the elaborator's solution store (`Solutions`), minted monotonically by an `Entropy`. A newtype so it can never be confused with the other `usize`-shaped notions the certifier juggles (de Bruijn indices, telescope arities, variant tags, `Nat` magnitudes).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived(key)]
pub struct MetavarId(pub usize);

impl From<usize> for MetavarId {
    fn from(raw: usize) -> Self {
        Self(raw)
    }
}

impl Mint for MetavarId {
    fn mint(entropy: u64) -> Self {
        Self(usize::mint(entropy))
    }
}

impl fmt::Display for MetavarId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// A metavariable: a placeholder term standing for an as-yet-unknown subterm, born from a surface hole `?` and (possibly) solved by unification. The solution, when one exists, lives in the elaborator's solution store (`Solutions`), keyed by `id`, spelled with the *birth telescope's* free names.
///
/// `origin` rides with the node and says what minted it — a silent hole, an elaborator-inserted implicit/witness argument (zonk's unsolved report then names the slot instead of a bare id), or a written goal `?` (zonk reports it unconditionally). Each id is minted exactly once, with its origin, so every occurrence of an id carries the same origin and the derived equality never splits an id.
///
/// `spine` is the delayed substitution — one term per binder of the birth telescope (`MetaEntry::telescope` order), recording what that binder corresponds to at this occurrence. Identity (`Var::free(name)`) at birth. The entries are ordinary term content: `traverse` walks them, so `close` captures them and `open` substitutes them, and the mapping survives re-closing under fresh names — which is what lets a solution mentioning a sibling binder resolve correctly wherever the occurrence ends up. An empty spine is a hole's or a goal's as it is opened, before its birth, and resolves as the identity. The entries are terms of Core whichever term holds the node, a solution being read through them.
///
/// The spine is persistent and carries its own facts ([`MetavarSpine`]): every metavariable born under one scope shares the scope's identity spine, and a node holding one derives its hash and flags without reading it, which is what keeps minting a metavariable O(1) instead of O(|Γ|).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Metavar {
    pub id: MetavarId,
    #[archived_with(crate::AsSpineEntries)]
    pub spine: MetavarSpine,
    pub origin: MetavarOrigin,
}

impl Metavar {
    /// Whether this is a silent hole — the one origin an elaboration site may special-case (infer over, synthesize for, refuse as unpinned). Every other origin, the written goal above all, takes the site's general path; see [`MetavarOrigin`].
    pub fn is_hole(&self) -> bool {
        matches!(self.origin, MetavarOrigin::Hole)
    }
}

/// A sort: a universe of a quality, at its level. `Type u` and `Prop u` are the two a program writes, and both are typed `Type (u + 1)`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Sort {
    pub quality: Quality,
    pub level: Level,
}

impl Sort {
    /// Whether no sort of this one's quality is below it: `Type 0` or `Prop 0`, and never one whose quality is open. A type at such a sort has it for its own, with nothing read of the type.
    pub fn is_least(&self) -> bool {
        self.quality.is_ground() && self.level.is_zero()
    }

    /// `Type` at `level`.
    pub fn type_at(level: Level) -> Sort {
        Sort {
            quality: Quality::Type,
            level,
        }
    }

    /// `Prop` at `level`.
    pub fn prop_at(level: Level) -> Sort {
        Sort {
            quality: Quality::Prop,
            level,
        }
    }

    /// The quality of a record of fields at `this` and at `that`: a type's where either is one, a proposition's where both are, and an open one where it is the only one that is not a proposition's. Two open qualities apart have no join a sort can state, and are read as a type's, which is what a quality nothing decides closes as.
    pub fn join(this: Quality, that: Quality) -> Quality {
        match (this, that) {
            (Quality::Type, _) | (_, Quality::Type) => Quality::Type,
            (Quality::Prop, other) | (other, Quality::Prop) => other,
            (this, that) if this == that => this,
            _ => Quality::Type,
        }
    }

    /// Whether this is a sort of propositions. One whose quality is open is not: irrelevance is taken where a type is known a proposition, and a sort not decided yet, or left to a caller, is not known one.
    pub fn is_prop(&self) -> bool {
        self.quality.is_prop()
    }

    /// The universe term this sort denotes: what a type former reports as its own type.
    pub fn term(self) -> Term {
        Term::from(Subterm::Sort(self))
    }

    /// This sort with a scheme's own parameters read as `universes` states them, as [`instantiate_universes`](crate::instantiate_universes) reads a term's.
    pub fn at(&self, universes: &Universes) -> Result<Sort, UniverseError> {
        Ok(Sort {
            quality: self.quality.instantiate(&universes.qualities)?,
            level: self.level.instantiate(&universes.levels)?,
        })
    }
}

/// A sort whose quality is ground ([`Quality::is_ground`]): `Type` or `Prop`, never one left to a caller and never one still to be settled. It is what a judgment answers of a type, and what a family or a record is declared into, whose every use reads the one sort its entry holds.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub enum GroundSort {
    Type(Level),
    Prop(Level),
}

impl GroundSort {
    /// `sort`, where its quality is ground.
    pub fn of(sort: &Sort) -> Option<GroundSort> {
        match sort.quality {
            Quality::Type => Some(GroundSort::Type(sort.level.clone())),
            Quality::Prop => Some(GroundSort::Prop(sort.level.clone())),
            Quality::Param(_) | Quality::Meta(_) => None,
        }
    }

    /// This sort as a sort of any quality is held.
    pub fn sort(self) -> Sort {
        match self {
            GroundSort::Type(level) => Sort::type_at(level),
            GroundSort::Prop(level) => Sort::prop_at(level),
        }
    }

    /// The universe term this sort denotes ([`Sort::term`]).
    pub fn term(self) -> Term {
        self.sort().term()
    }

    /// The level this sort is at, whichever of the two it is.
    pub fn level(&self) -> &Level {
        let (GroundSort::Type(level) | GroundSort::Prop(level)) = self;

        level
    }

    /// This sort at `level`.
    pub fn at_level(&self, level: Level) -> GroundSort {
        match self {
            GroundSort::Type(_) => GroundSort::Type(level),
            GroundSort::Prop(_) => GroundSort::Prop(level),
        }
    }

    /// This sort with a scheme's own parameters read as `universes` states them, as [`Sort::at`] reads a sort of any quality.
    pub fn at(&self, universes: &Universes) -> Result<GroundSort, UniverseError> {
        Ok(self.at_level(self.level().instantiate(&universes.levels)?))
    }

    /// Whether this is a strict proposition: the question proof irrelevance turns on.
    pub fn is_prop(&self) -> bool {
        matches!(self, GroundSort::Prop(_))
    }
}

/// Rebuilt with its level, and no value of the binding discipline ([`Bound`]): it holds a level and no term, so a walk that reads a value's levels off the terms it holds would pass over this one's in silence.
impl<T: Shaped, U: Shaped> Traverse<T, U> for GroundSort {
    type Into = GroundSort;

    fn traverse<V: Visitor<T, U>>(&self, visit: &mut V) -> GroundSort {
        self.at_level(visit.level(self.level()))
    }
}

/// A reference to a declaration at the levels, and the qualities, this occurrence chose: none where the declaration is monomorphic, so every reference to a declaration an elaborated term holds is one.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
#[curios_archive::archived]
pub struct Instance {
    /// The declaration this occurrence instantiates. A global, as a family's and a constructor's name is, so that a binder no scheme governs — a local, a bound variable, a `let` — has no spelling here; the nominal normal forms carry their instance in their own universe vectors instead (see `Term::stamp_declaration_node`).
    ///
    /// A recursion's member is such a name. Its levels are its declaration's, and a group binds none of its own ([`RecGroup`]), so one instance states every level the member is read at.
    pub name: Global,
    pub universes: Universes,
}
