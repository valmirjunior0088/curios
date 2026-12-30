//! The eliminators: what a match is typed by, each as the three steps a caller takes it in.
//!
//! An eliminator *resolves* its scrutinee and its result, *enters* a case, which is the frame an arm is typed in and the type it is typed at, and *rebuilds* the match from its arms ([`NominalSplit`], [`BoolSplit`], [`SwitchSplit`], [`NatSplit`], [`SequenceSplit`]). What an arm's body is comes from whoever asked: a match written one level deep hands its lowered arm to be checked ([`elaborate_match`]), and the matrix compiler hands the rows of the case over the columns left (`matrix`). So what an arm assumes is stated once and read by both.

mod circles;

mod convoy;
use convoy::*;

mod named_above;
use named_above::*;

mod own_names;
use own_names::*;

mod steps;
use steps::*;
pub use steps::{Equated, beneath_equation, solutions_of, stand_beneath_steps, stating};

use {
    super::{
        Expectation, Fill, Misaligned, Mode, align, elaborate, record_keyword, stands_at,
        written_fields,
    },
    crate::{
        BinderSite, Context, DEAD_ARM_ALLOWANCE, DeadArm, EnteredCase, Error, Given, HeldFrames,
        InductCase, LINT_ALLOWANCE, Outcome, Passed, RecordKeyword, ScrutineeCase, SortReader,
        StandingMatch, TypedUse, WrittenAs, called_for, check, check_as, check_is_sort, comes_to,
        contradicted_guard, decided_sort_of, differ, enter_catch_all, enter_induct_case,
        enter_value_case, equal_to_value, expect, hold_at_one_instance, hold_prop, holding,
        in_scope, is_prop, locals_outside_spines, matched_on, may_be_at_one_instance, mismatch,
        one_once_joined, pending, quality_of, read_outside_spines, read_through_unnamed,
        read_through_unnamed_but, reduce_with, refuted_guard, resolved_for_display, said_by,
        solve_case_indices, stuck_on_metavar, subsume_outcome, undetermined_type,
        zonk_solved_term_metas,
    },
    curios_common::{InfixOp, Plicity},
    curios_core::{
        Advance, Atom, Build, Carrier, Cases, Entry, Exhaustion, Free, FreeMonoid, Global,
        InductArm, InductDecl, InductType, Instance, Intrinsic, IntrinsicHead, Keys, Layer, Many,
        Match, Nat, One, Probe, Quality, Scope, StructType, Subterm, Telescope, Term, Traverse,
        Two, Universes, Visit, goal_at, value_former,
    },
    curios_num::{Binary, Natural},
    curios_rules::{Invert, constructed, contracted, wholly_pinned},
    curios_surface::{Lowered, Node, WrittenPlace, embed},
    curios_tracing::profile,
    std::{
        collections::{HashMap, HashSet},
        mem,
        rc::Rc,
        slice,
    },
};

/// A match's scrutinee, elaborated once before any arm is: rebuilt, beside its type as it was inferred, which a refusal states, and that type reduced — what every eliminator reads its carrier off.
#[derive(Clone)]
pub struct Scrutinee {
    term: Term,
    /// What the rebuilt match stands over: the term, or the local a match computed it to ahead of its arms.
    stands: Term,
    /// The value its author matches on: the term, and the character or the text where the term is the field of it a dispatch reads.
    subject: Term,
    written: Term,
    type_: Term,
    /// Whether its match leaves a case of it to no arm, so that what it computes to is asked where nothing read says which case it is at ([`known`]).
    uncovered: bool,
    /// The name bound above its match that keeps the type it was declared at, where one is ([`Scrutinee::named_above`]).
    kept: Option<Term>,
    /// The equation of each index with the variable put for it, where the match is the body of a function a proof is handed to ([`WrittenAhead::Handed`]).
    told: Vec<Equated>,
}

impl Scrutinee {
    /// Whether a constructor's value is read of it where its match stands ([`read_case`]), which is then its arm at the parts that value holds.
    fn is_read(&self, context: &mut Context) -> Result<bool, Error> {
        let Subterm::InductType(family) = &*self.type_ else {
            return Ok(false);
        };
        let read = read_case(
            context,
            [&self.term, &self.stands, &self.type_],
            |context, value| constructor_apart(context, &family.name, value),
        )?;

        Ok(read.is_some())
    }

    /// `head` elaborated as a scrutinee.
    pub fn read(context: &mut Context, head: &Lowered) -> Result<Self, Error> {
        let (head, head_type) = elaborate(context, head, Mode::Infer)?;

        // The scrutinee is read with its solved metavariables substituted, and so is the goal an arm is checked at: an arm's goal takes the case where the scrutinee occurs in it (`goal_at`), found by identity, and an operator reaches its concept through a witness metavariable of its own, solved and not yet spliced, so two spellings of one comparison are two terms until both are substituted.
        //
        // A local nobody named is read as what it was bound to, in a guard's condition as in the scrutinee, so an arm's equation, its goal and a report are the expression's, as they are where the match stands over it.
        let stands = zonk_solved_term_metas(context, &head);
        let term = read_through_unnamed(context, &stands);
        // But for a name that keeps the type of a value matched around: the case at which that value is read is at another, and what is said of it here is said of the name.
        let written = read_through_unnamed_but(context, &head_type, |name| {
            keeps_the_type_of(context, name).is_some()
        });

        Ok(Self {
            subject: term.clone(),
            term,
            stands,
            type_: reduce_with(context, &written)?,
            written,
            uncovered: false,
            kept: None,
            told: Vec::new(),
        })
    }

    /// This scrutinee, a case of it left to no arm where `uncovered`.
    pub fn uncovered(self, uncovered: bool) -> Self {
        Self { uncovered, ..self }
    }

    /// Whether the scrutinee is a byte, which a dispatch takes apart by its values.
    pub fn is_byte(&self) -> bool {
        matches!(&*self.type_, Subterm::Intrinsic(Intrinsic::ByteType))
    }

    /// Whether the scrutinee is a natural, or of a type nothing has decided yet, which a literal decides as one.
    pub fn takes_naturals(&self, context: &Context) -> bool {
        matches!(&*self.type_, Subterm::Intrinsic(Intrinsic::NatType)) || self.is_undecided(context)
    }

    /// Whether the scrutinee is an `Int`, which a dispatch takes apart by its signed keys.
    pub fn is_int(&self) -> bool {
        matches!(&*self.type_, Subterm::Intrinsic(Intrinsic::IntType))
    }

    /// Whether the scrutinee is a `Bool`, whose numerals `0` and `1` are its two cases.
    pub fn is_bool(&self) -> bool {
        matches!(&*self.type_, Subterm::Intrinsic(Intrinsic::BoolType))
    }

    /// Whether the scrutinee is of a type nothing has decided yet.
    pub fn is_undecided(&self, context: &Context) -> bool {
        stuck_on_metavar(context, &self.type_)
    }

    /// Whether the scrutinee is a `/std/Char`, which a dispatch on its literals reads as its code point ([`Scrutinee::of_char`]).
    pub fn is_char(&self, context: &Context) -> bool {
        self.is_structure(&Global::Authored(
            context.syntax().character.character.authored(),
        ))
    }

    /// Whether the scrutinee is a `/std/Str`, which a string pattern takes apart by its bytes ([`Scrutinee::of_text`]).
    pub fn is_text(&self, context: &Context) -> bool {
        self.is_structure(&Global::Authored(context.syntax().string.string.authored()))
    }

    /// Whether the scrutinee is the structure `name`, which takes no parameter.
    fn is_structure(&self, name: &Global) -> bool {
        matches!(&*self.type_, Subterm::StructType(StructType { name: of, params, .. }) if of == name && params.is_empty())
    }

    /// The character as its code point, the field its literal is built with: a dispatch on a `Char`'s literals is a natural's, as a byte's is, so Core and the certifier hold nothing new for it.
    pub fn of_char(self, context: &Context) -> Self {
        let code = Term::intrinsic(Intrinsic::NatType);
        let character = Global::Authored(context.syntax().character.character.authored());
        Self {
            term: Term::proj_struct(self.term, character, 0),
            stands: Term::proj_struct(self.stands, character, 0),
            subject: self.subject,
            written: code.clone(),
            type_: code,
            uncovered: self.uncovered,
            kept: None,
            told: Vec::new(),
        }
    }

    /// The string as its bytes, the field its literal is built with: a string pattern is the closed run of its bytes, so Core and the certifier hold nothing new for it. A scrutinee of a type nothing has decided yet is held to `Str`, which the pattern names.
    pub fn of_text(self, context: &mut Context) -> Result<Self, Error> {
        let string = Global::Authored(context.syntax().string.string.authored());
        if stuck_on_metavar(context, &self.type_) {
            let text = context.named_structure(context.syntax().string.string)?;
            expect(context, &embed(&self.term), &self.type_, &text)?;
        }

        let bytes = Term::intrinsic(Intrinsic::BytesType);
        Ok(Self {
            term: Term::proj_struct(self.term, string, 0),
            stands: Term::proj_struct(self.stands, string, 0),
            subject: self.subject,
            written: bytes.clone(),
            type_: bytes,
            uncovered: self.uncovered,
            kept: None,
            told: Vec::new(),
        })
    }

    /// The type the scrutinee is read at.
    pub fn type_(&self) -> &Term {
        &self.type_
    }

    /// The value its author matches on.
    pub fn subject(&self) -> &Term {
        &self.subject
    }

    /// The type the scrutinee was inferred at, as it was written.
    pub fn written(&self) -> &Term {
        &self.written
    }

    /// The rebuilt scrutinee and its type, required to be the given intrinsic type; any other is refused as a mismatch of the type as written against it. A type nothing has decided yet, stuck on a metavariable — a written goal's stand-in is one — is held to that type, which the arms name, as a checked term's is.
    fn of_intrinsic(
        self,
        context: &mut Context,
        expected: IntrinsicHead,
    ) -> Result<(Term, Term), Error> {
        let Self {
            term: head,
            written,
            type_,
            ..
        } = self;
        let carrier: Term = Subterm::Intrinsic(match expected {
            IntrinsicHead::Nat => Intrinsic::NatType,
            IntrinsicHead::Int => Intrinsic::IntType,
            IntrinsicHead::Byte => Intrinsic::ByteType,
            IntrinsicHead::Bool => Intrinsic::BoolType,
            IntrinsicHead::Bytes => Intrinsic::BytesType,
        })
        .into();
        if stuck_on_metavar(context, &type_) {
            expect(context, &embed(&head), &type_, &carrier)?;

            return Ok((head, carrier));
        }
        let carried = match expected {
            IntrinsicHead::Nat => matches!(&*type_, Subterm::Intrinsic(Intrinsic::NatType)),
            IntrinsicHead::Int => matches!(&*type_, Subterm::Intrinsic(Intrinsic::IntType)),
            IntrinsicHead::Byte => matches!(&*type_, Subterm::Intrinsic(Intrinsic::ByteType)),
            IntrinsicHead::Bool => matches!(&*type_, Subterm::Intrinsic(Intrinsic::BoolType)),
            IntrinsicHead::Bytes => {
                matches!(&*type_, Subterm::Intrinsic(Intrinsic::BytesType))
            }
        };

        match carried {
            true => Ok((head, type_)),
            false => Err(mismatch(
                context,
                &embed(&head),
                Some(&head),
                &written,
                &carrier,
                None,
            )),
        }
    }
}

/// The refusal `refuse` builds of a scrutinee whose type, `written`, came to `reduced`, each shown as its reader can write it ([`resolved_for_display`]), and with how what the pattern takes apart is had from the value where it is ([`Error::Instead`]): a `!` where the value is an action, a `match` where one constructor holds a value whose type, reduced, the pattern `takes` ([`holding`]), and a call where the value is a function that answers one ([`called_for`]). Every pattern refused by the type of what it takes apart is refused here but one of truth values or of bytes, whose column is held to its carrier and is told a mismatch as any term is.
pub fn refused_scrutinee(
    context: &mut Context,
    [head, written, reduced]: [&Term; 3],
    takes: impl Fn(&Subterm) -> bool + 'static,
    refuse: impl FnOnce(Term, Term) -> Error + 'static,
) -> Error {
    pending(
        context,
        [head, written, reduced],
        move |reporting, [head, written, reduced]| {
            let given = match reporting.holds_an_io(&reduced) {
                true => Some(Given::Action),
                false => holding(reporting, &reduced, |_, held| takes(held)).or_else(|| {
                    called_for(reporting, [&head, &reduced], |context, answer| {
                        reduce_with(context, answer).is_ok_and(|answer| takes(&answer))
                    })
                }),
            };
            let refused = refuse(
                resolved_for_display(reporting, &written),
                resolved_for_display(reporting, &reduced),
            );

            match given {
                Some(given) => Error::Instead {
                    given,
                    error: Box::new(refused),
                },
                None => refused,
            }
        },
    )
}

/// The fields of `type_` as a pattern writes them, in order, where it is a structure whose fields may be read here: what arms that name constructors, or a tuple pattern, are likely written for is what one of them holds. `None` for any other type, and for a structure that is private here.
pub fn fields_read_here(context: &Context, type_: &Term) -> Option<Vec<String>> {
    let Subterm::StructType(StructType { name, .. }) = &**type_ else {
        return None;
    };
    let structure = context.struct_decl(name)?;
    let read = matches!(record_keyword(context, name), RecordKeyword::Struct)
        && !context.closed_representation(name, structure.rep_public);

    read.then(|| {
        let fields = structure.fields();
        written_fields(&fields.labels(), &fields.marks())
    })
}

/// The goal a match's arms inhabit, `written` being the goal lowering minted or a rebuilt match holds: the expected type where the match is checked, which each arm inhabits at its case with the scrutinee standing for it, and where it is inferred the written goal checked as a type, which the arms then solve. A match whose arms answer types that depend on their case is therefore checked, as a `let` or a signature checks it.
pub fn resolve_goal(context: &mut Context, written: &Lowered, mode: &Mode) -> Result<Term, Error> {
    match mode {
        Mode::Check(expected) => Ok(zonk_solved_term_metas(context, &expected.type_)),
        Mode::Infer => {
            let goal = check_is_sort(context, written)?.0;
            if let Subterm::Metavar(result) = &*goal {
                context.mark_match_result(result.id);
            }

            Ok(goal)
        }
    }
}

/// One arm of a split whose cases are values of an intrinsic type, at its case value, in a frame of its own ([`in_arm`]): `body` is handed the type the arm is typed at and answers the arm, with each of `binders` assumed at its type, the scrutinee refined to the case, the locals its solution re-types re-assumed, and the result taken there. One at another case than `known`, what the scrutinee is read to be, is typed where the match stands instead ([`Known::elsewhere`]).
fn split_arm(
    context: &mut Context,
    head: &Term,
    goal: &Term,
    value: &Term,
    binders: &[(&Free, &Term)],
    known: Option<&Term>,
    body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
) -> Result<Term, Error> {
    in_arm(context, head, value, |context, ruled_out| {
        for (binder, type_) in binders {
            context.assume(binder, type_);
        }
        if let Some(known) = known {
            context.open_arm(head, value);
            *ruled_out = Some(context.known_elsewhere([head, known, value]));
            return body(context, goal.clone());
        }
        let [goal, over] = over_its_value(context, goal, head);
        enter_value_case(context, head, value)?;
        body(
            context,
            goal_in_arm(&goal, &over, [&[], &[]], (value, value)),
        )
    })
}

/// The type the arm at `value` of a match on `head` at `goal` is typed at: `read_as` where it holds `head`, the side each variable of `named` was solved by, and each `match` it holds on a value written as the arm that takes it ([`decided`]).
///
/// **What else the case solves keeps its name**, which stands for its solution in the arm and is read so by both checkers. A goal says more than what an arm is held to: a hidden argument is found from it, and a term put for a name there would be computed again by a run that has the name's value, and be no smaller where the name is. `head` alone is looked for as `solutions` have it ([`put_for`]).
///
/// **A goal is written again at every match its arm holds**, so one that restated a decision the case has made would hold every arm of it at each: a derived order's laws, whose goals match both values on every constructor, were the cube of the constructors. The certifier is handed the shorter goal and holds it to its own by conversion. A goal that names nothing the case decides is answered as it stands, and not walked.
fn goal_in_arm(
    goal: &Term,
    head: &Term,
    [named, solutions]: [&[(Free, Term)]; 2],
    (read_as, value): (&Term, &Term),
) -> Term {
    let at_case = as_solved(&put_for(goal, head, solutions, read_as), named);

    match at_case == *goal {
        true => at_case,
        false => decided_at(&at_case, read_as, value),
    }
}

/// `goal` with `value` for each place it holds `head` at, the two read as `solutions` have them: a value an arm around solved holds the variables of its index, which the goal may name otherwise. What stands around it is as it was written.
fn put_for(goal: &Term, head: &Term, solutions: &[(Free, Term)], value: &Term) -> Term {
    if matches!(&**head, Subterm::Var(_)) {
        return goal_at(goal, head, value);
    }
    let sought = head.substitute(solutions);
    let form = mem::discriminant(&**head);
    let (solutions, value) = (solutions.to_vec(), value.clone());

    goal.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, term: &Term| {
            (mem::discriminant(&**term) == form && term.substitute(&solutions) == sought)
                .then(|| value.clone())
        },
    )))
}

/// `term` with each variable of `solutions` read as its solution. Closed over and opened, which reaches the names a hole is read at, as a substitution does not.
fn as_solved(term: &Term, solutions: &[(Free, Term)]) -> Term {
    let (names, values): (Vec<_>, Vec<_>) = solutions
        .iter()
        .map(|(name, solution)| (name, solution))
        .unzip();

    Scope::close(Many(names.len()), &names, term.clone()).open(&values)
}

/// The local an arm around refined that `name` stands for, as the name a match binds above itself does ([`Scrutinee::named_above`]): `name` keeps the type that local was declared at, where the local has its case's.
pub fn keeps_the_type_of(context: &Context, name: &Free) -> Option<Free> {
    let Subterm::Var(var) = &**context.definition_body(name)? else {
        return None;
    };
    let local = var.as_free().copied()?;

    context.refinement_of(&local).is_some().then_some(local)
}

/// `goal` and `head` as an arm of a match on `head` is typed over them: as they are written, or, where `head` is a local that stands for a value whose match stands ([`called_parts`]) or for another local, and the goal holds what it stands for, that for each. The case is then put for the value wherever the goal holds it, whatever name the goal was stated over: under `refl()` of an `Eq()(o, some(f(0)))` an `Is(o)` is stated over the equation's side and names no `o`, and the arm `some(b)` answers an `Is(some(b))` all the same.
///
/// **Of the goal's names, those that hold the value or a part of it are read, and no other**, so a report shows the rest in its author's words. No other is needed: wherever the goal, read whole as the certifier reads it, holds the value, a name of the goal holds all of it, or each name the goal writes it with holds a part. Under `some(w)` of a match on `q`, an `Is(q, o)` is an `Is(some(w), o)`, whose first is the value too once a proof makes `w` be `f(0)`.
///
/// Read before the arm is entered, past which a local reads as the arm's case.
fn over_its_value(context: &Context, goal: &Term, head: &Term) -> [Term; 2] {
    let as_written = [goal.clone(), head.clone()];
    if !matches!(&**head, Subterm::Var(_)) {
        return as_written;
    }
    let value = context.certifier_spelling(head);
    let is_another_local = matches!(&*value, Subterm::Var(_)) && value != *head;
    if !is_another_local && called_parts(context, &value).is_empty() {
        return as_written;
    }

    let goal = zonk_solved_term_metas(context, goal);
    let held = locals_outside_spines(&goal)
        .into_iter()
        .map(|name| (name, context.certifier_spelling(&Term::free_var(&name))))
        .filter(|(_, held)| held.mentions_term(&value) || value.mentions_term(held))
        .collect::<Vec<_>>();
    let read = read_outside_spines(&goal, &held);

    match read.mentions_term(&value) {
        true => [read, value],
        false => as_written,
    }
}

/// `term` with each `match` it holds on a value its arms tell apart, under any binder, written as the arm that takes it, by the step a reduction takes ([`contracted`]). No name is unfolded and nothing else is reduced.
///
/// **It asks of no value whose case it is**, so a term has one decided spelling, whichever arm decided it and whoever wrote the value: an equation's side is met in a goal by its spelling, and an arm decides the goal and not the side ([`Convoy`]).
///
/// **A pass writes each such `match` it meets as its arm, and what the arm holds is the next pass's**: what is put in a node's place is not descended into, and each pass is memoized on node identity, so an arm several matches share is written once a pass and not once for each way to it. A pass that writes none is the last, as many of them as such matches nest and one more.
fn decided(term: &Term) -> Term {
    decided_where(term, None)
}

/// `term` decided ([`decided`]), a `match` on `read_as`, a name that stands for `value`, among those decided.
pub fn decided_at(term: &Term, read_as: &Term, value: &Term) -> Term {
    decided_where(term, Some((read_as.clone(), value.clone())))
}

fn decided_where(term: &Term, stands_for: Option<(Term, Term)>) -> Term {
    let mut term = term.clone();
    loop {
        let stands_for = stands_for.clone();
        let mut visit = Visit::rewriting_shared(Box::new(move |_, node: &Term| match &**node {
            // A value is a constructor's or an operation's node, and a match on any other head is passed over unread.
            Subterm::Match(Match { head, .. })
                if matches!(&**head, Subterm::Variant(_) | Subterm::Intrinsic(_)) =>
            {
                contracted(node)
            }
            Subterm::Match(Match { head, goal, cases }) => stands_for
                .as_ref()
                .filter(|(name, _)| name == head)
                .and_then(|(_, value)| {
                    contracted(&Term::from(Subterm::Match(Match {
                        head: value.clone(),
                        goal: goal.clone(),
                        cases: cases.clone(),
                    })))
                }),
            _ => None,
        }));
        let written = term.traverse(&mut visit);
        if written == term {
            return written;
        }
        term = written;
    }
}

/// What a scrutinee is known to be where its match stands ([`known`]): one of its cases, and what stands for each part the case holds.
pub struct Known<C> {
    case: C,
    /// The scrutinee as what it is known to be: what the report of an arm at another case says of it.
    value: Term,
    parts: Vec<Term>,
    /// Whether the case was computed ([`computed_case`]), and not read.
    computed: bool,
    rebuilt: RebuiltAs,
}

/// What a match on a scrutinee whose case is known is rebuilt as ([`Known`]).
enum RebuiltAs {
    /// The arm of the case at the parts, beneath the lines that claim a case that was computed ([`computed_case`]), none where it was read.
    AtTheParts(Vec<(Free, Term, Term)>),
    /// The match, within a function that says the case, its arm under names of its own ([`own_names`]).
    Apart(Box<OwnNames>),
}

impl<C: PartialEq> Known<C> {
    /// Whether the arm at `case` may be left to no row: the scrutinee is known to be at another, whose arm the match is.
    fn leaves_out(known: &Option<Self>, case: &C) -> bool {
        known.as_ref().is_some_and(|known| known.case != *case)
    }

    /// What the scrutinee is read to be, where that is of another case than `case`: the arm at `case` is then typed where the match stands, at the match's own type and with nothing assumed of the scrutinee, whatever the match is on. Assumed the arm's case, a number `k + 1` would be `0` in it where `true` is not `false`, no equation being recorded between two closed values; and a type that names the scrutinee would be read at the arm's case in the goal or in the locals alone, so that no local of that type would answer it. The certifier meets no such arm, the match being the arm of the value ([`Known::rebuilt`]).
    ///
    /// **A case that was computed rules none out here.** It is asked only where a case is left to no arm ([`known`]), so an arm would be typed by whether another is written.
    fn elsewhere<'k>(known: &'k Option<Self>, case: &C) -> Option<&'k Term> {
        known
            .as_ref()
            .filter(|known| !known.computed && known.case != *case)
            .map(|known| &known.value)
    }

    /// The match as it is rebuilt where it is not written apart, `taken` being the arm of the case at its parts.
    fn rebuilt(&self, taken: Term) -> Term {
        match &self.rebuilt {
            RebuiltAs::AtTheParts(claimed) => Term::let_block(claimed.clone(), taken),
            // An arm that takes every case names no part of this one.
            RebuiltAs::Apart(_) => taken,
        }
    }

    /// The function the match is written as, where its arm keeps names of its own: a case that holds a part is the one the scrutinee is then at.
    fn apart(&self) -> Option<&OwnNames> {
        match &self.rebuilt {
            RebuiltAs::Apart(own) => Some(own),
            RebuiltAs::AtTheParts(_) => None,
        }
    }
}

/// What a split was handed no arm for, where it is asked for one.
const LEFT_OUT: &str =
    "an arm is left to no row only where the scrutinee is known to be at another case";

/// Which of its two cases a number, a list or bytes is at.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Front {
    /// `0`, or no element.
    Empty,
    /// One past a number, or an element ahead of what follows it.
    Cons,
}

/// The case a scrutinee is at where its match stands, with what stands for each part of it by the binders of the arm that takes it, read and never reduced. `apart` reads a value as one of the cases the match has. Such a match is its arm at the parts, which is what reduction makes of it whatever the other arms say: the arm's names say of the parts what the parts say of themselves, and an arm of another case may be left to no row.
///
/// **A match on a term an arm around it is on takes that arm's names** ([`names_around`]), `k` of `n = k + 1` also once a match on `k` is at `i + 1`, so what other matches took apart between the two decides nothing. The name and not what it was solved to, which is computed again at each place that reads it, and which the size order does not hold below `n` where an index solved `k`.
///
/// Where no arm is on it, the parts are read off `head` as the certifier is handed it, a local as what it was solved to and a constructor as it is written, and each is to stand for itself ([`stands_for_itself`]). What an equation alone says of any other term is no case read, `true` no more than `3`: a call a proof finds there leaves its match standing, which runs the call, and whose name for the `2` the size order holds below it.
fn read_case<C: PartialEq>(
    context: &mut Context,
    scrutinee: [&Term; 3],
    apart: impl Fn(&Context, &Term) -> Option<(C, Vec<Term>)>,
) -> Result<Option<Known<C>>, Error> {
    let [head, ..] = scrutinee;
    let spelled = context.certifier_spelling(head);
    let value = known_as(context, &spelled);
    let Some((read, case)) = [&spelled, &value]
        .into_iter()
        .find_map(|read| apart(context, read).map(|(case, _)| (read.clone(), case)))
    else {
        return Ok(None);
    };
    let of_case = |context: &Context, value: &Term| {
        apart(context, value)
            .filter(|(at, _)| *at == case)
            .map(|(_, parts)| parts)
    };
    let (parts, own) = match names_around(context, head, &value, of_case) {
        Some(names) => (names, None),
        None => {
            let Some(parts) = of_case(context, &spelled)
                .filter(|parts| parts.iter().all(|part| stands_for_itself(context, part)))
            else {
                return Ok(None);
            };
            let own = written_apart(context, scrutinee, &read, &parts)?;

            (parts, own)
        }
    };

    Ok(Some(Known {
        case,
        value: read,
        parts,
        computed: false,
        rebuilt: own.map_or_else(
            || RebuiltAs::AtTheParts(Vec::new()),
            |own| RebuiltAs::Apart(Box::new(own)),
        ),
    }))
}

/// The constructor of `family` that `value` is a value of as it stands, with the payload it holds: its node's, or that of a call of it, which takes its family's parameters ahead of its payload. A call is told by its name, so no other function's body is read to learn that it builds nothing.
fn constructor_apart(
    context: &Context,
    family: &Global,
    value: &Term,
) -> Option<(Atom, Vec<Term>)> {
    match &**value {
        Subterm::Variant(variant) => Some((variant.tag.clone(), variant.payload.clone())),
        Subterm::Apply(apply) => {
            let Subterm::Instance(Instance { name, .. }) = &*apply.head else {
                return None;
            };
            let declared = context.induct_decl(family)?;
            let tag = declared
                .constructor_order()
                .find(|tag| family.member(tag.as_str()) == Some(*name))?;
            let arity = declared.payload_plicities(tag)?.len();
            let parameters = apply.arguments.len().checked_sub(arity)?;

            Some((
                tag.clone(),
                apply.params().skip(parameters).cloned().collect(),
            ))
        }
        _ => None,
    }
}

/// The function a match on a scrutinee known to be `value` is written as, `parts` what that holds, where its arm keeps names of its own: `None` where no name of it is another term's to lend, the case holding no part or the scrutinee being no variable, and where the attempt lends them, which is noted ([`WrittenAs`]).
///
/// **A call lends its parts always**: nothing the size order holds is below it, so a name of the arm's own would be below nothing, where the part may be.
fn written_apart(
    context: &mut Context,
    [head, stands, type_]: [&Term; 3],
    value: &Term,
    parts: &[Term],
) -> Result<Option<OwnNames>, Error> {
    if parts.is_empty() || !is_read_off_a_variable(context, head) {
        return Ok(None);
    }
    if context.writes_second_matches() != WrittenAs::Apart {
        context.note_lent_names();
        return Ok(None);
    }

    OwnNames::of(context, [stands, type_], value)
}

/// Whether `head` is a variable, or a field read off one, each `let` read through: what a call may hand on a part of.
fn is_read_off_a_variable(context: &Context, head: &Term) -> bool {
    let mut read = context.by_value(head);
    loop {
        read = match &*read {
            Subterm::Var(var) => return var.as_free().is_some(),
            Subterm::Proj(proj) => proj.head.clone(),
            _ => return false,
        };
    }
}

/// What is known of a scrutinee: what is read of it ([`read_case`]), and where that is nothing what is computed of it ([`computed_case`]).
fn known<C: PartialEq>(
    context: &mut Context,
    scrutinee: [&Term; 3],
    uncovered: bool,
    apart: impl Fn(&Context, &Term) -> Option<(C, Vec<Term>)>,
) -> Result<Option<Known<C>>, Error> {
    match read_case(context, scrutinee, &apart)? {
        Some(read) => Ok(Some(read)),
        None => computed_case(context, scrutinee, uncovered, apart),
    }
}

/// The case a scrutinee nothing is read of ([`read_case`]) comes to, where its match leaves a case to no arm, `uncovered`: by the reduction the report of an arm never taken asks by ([`comes_to`]). Not asked of a local that no guard around the match can be on ([`is_itself`]).
///
/// **A match with every arm written reduces nothing for it at a declaration's first attempt**, and is noted. Where the declaration is a recursion not shown to end, or is refused, it is attempted again with those computed too ([`WrittenAs::Computed`]), if one of them comes to a case ([`other_ways`]): the arm of `wrap(k)` at `some(j)` then names `k`, which is below `k + 1`, where `j` is below nothing. Each is then computed as it was asked, on an allowance of its own ([`comes_to_soon`]), and one that takes more stands.
///
/// **Each part is to stand for itself** ([`stands_for_itself`]), as one that is read is. Over `some(half(n))` the match stands and every arm is written: with it gone, `half(n)` would be run again wherever the arm names it.
///
/// **The arm stands beneath two lines nothing in it reads.** The first binds `stands`, the scrutinee, of type `type_`, so a call it makes runs whichever arms are written. The second states that what is bound is the value, with the proof that computes ([`equal_to_value`]). So the case is a claim the certifier types as it types any `let`, by its own reduction, and one taken wrongly is refused there: it has no rule of its own for a match that is gone. The claim names what is bound and not the call, which a proof may not be able to name.
fn computed_case<C: PartialEq>(
    context: &mut Context,
    scrutinee: [&Term; 3],
    uncovered: bool,
    apart: impl Fn(&Context, &Term) -> Option<(C, Vec<Term>)>,
) -> Result<Option<Known<C>>, Error> {
    let [head, stands, type_] = scrutinee;
    if !uncovered && context.writes_second_matches() == WrittenAs::Read {
        context.note_standing_match(head, type_);
        return Ok(None);
    }
    if is_itself(context, head, type_) {
        return Ok(None);
    }
    profile!("match_::computed");

    let value = match uncovered {
        true => comes_to(context, head).map_err(Error::on_a_case_left_out)?,
        false => match comes_to_soon(context, head) {
            Ok(Some(value)) => value,
            // Nothing it comes to, or the allowance spent first: the match stands, as asked of it where the first attempt ended ([`other_ways`]).
            Ok(None) | Err(_) => return Ok(None),
        },
    };
    let Some((case, parts)) = apart(context, &value)
        .filter(|(_, parts)| parts.iter().all(|part| stands_for_itself(context, part)))
    else {
        return Ok(None);
    };
    if let Some(own) = written_apart(context, scrutinee, &value, &parts)? {
        return Ok(Some(Known {
            case,
            value,
            parts,
            computed: true,
            rebuilt: RebuiltAs::Apart(Box::new(own)),
        }));
    }
    let bound = context.fresh(None);
    let Some((stated, proof)) = equal_to_value(context, (&bound, type_, stands), &value)? else {
        return Ok(None);
    };

    Ok(Some(Known {
        case,
        value,
        parts,
        computed: true,
        rebuilt: RebuiltAs::AtTheParts(vec![
            (bound, type_.clone(), stands.clone()),
            (context.fresh(None), stated, proof),
        ]),
    }))
}

/// The ways the matches of the attempt under way could be written otherwise, in the order they are attempted in: none where each would write what the attempt wrote. `refused` says that the attempt was refused, and `ran_out` is raised where the budget is why a scrutinee was not computed, whose match is then taken for one that stands.
///
/// **Apart, where a match on a variable was written at another term's names**, or would be were the variable computed: a call may then hand on a name below the variable. Asked of a recursion not shown to end alone, since a match that keeps names of its own says less than one that takes another's. **Computed, where a match left standing would be its arm were its scrutinee computed** ([`computed_case`]): a call may then hand on the part, `k` for the `j` of `match wrap(k) | some(j)`. **Unfolded, where a match on an equation was left at a goal that holds a call** ([`Convoy`]): its arm may then read the side the call computes to, which is not looked for here. Asked of a refusal alone, since what a goal is read at says nothing of how a recursion ends. It is the last, since it refuses an arm that the call as it is written answers.
///
/// Asked once the attempt is over, each scrutinee where its match stood and with nothing else in view. The case is looked for up to what the value is a value of, and not up to whether a program can state it ([`equal_to_value`]): an attempt made for one that cannot is one too many, and nothing more.
pub fn other_ways(context: &mut Context, refused: bool, ran_out: &mut bool) -> Vec<WrittenAs> {
    let standing = context.take_standing_matches();
    let [mut variable, mut call] = [false; 2];
    for StandingMatch {
        frames,
        scrutinee,
        type_,
    } in standing
    {
        let (is_a_variable, computed) = context.standing_alone_on(&frames, |context| {
            let is_a_variable = is_read_off_a_variable(context, &scrutinee);

            (is_a_variable, comes_to_a_case(context, &scrutinee, &type_))
        });
        match computed {
            Ok(comes_to_one) if is_a_variable => variable |= comes_to_one,
            Ok(comes_to_one) => call |= comes_to_one,
            Err(_spent) => *ran_out = true,
        }
    }

    let apart = context.is_undescended() && (context.lends_names() || variable);
    let computed = variable || call;
    let unfolded = refused && context.leaves_a_side_unsought();

    [
        (WrittenAs::Apart, apart),
        (WrittenAs::Computed, computed),
        (WrittenAs::Unfolded, unfolded),
    ]
    .into_iter()
    .filter_map(|(written, otherwise)| otherwise.then_some(written))
    .collect()
}

/// Whether `scrutinee`, of type `type_`, which nothing says the case of as it is read, computes to one that a match on it could be written as its arm at ([`computed_case`]). An error is the budget's, as [`comes_to_soon`]'s is.
fn comes_to_a_case(context: &mut Context, scrutinee: &Term, type_: &Term) -> Result<bool, Error> {
    if is_itself(context, scrutinee, type_) {
        return Ok(false);
    }

    Ok(comes_to_soon(context, scrutinee)?.is_some_and(|value| {
        is_at_a_case(context, &value) && called_parts(context, &value).is_empty()
    }))
}

/// What `scrutinee`, of a match with every arm written, comes to ([`comes_to`]), on an allowance of its own: `None` where it comes to nothing, and an error where it takes more than it is given. So a match too long to compute stands as it is written and takes nothing from another, whichever of the two is written first.
fn comes_to_soon(context: &mut Context, scrutinee: &Term) -> Result<Option<Term>, Error> {
    let allowance = context.first_allowance();

    context.aside(allowance, |context| comes_to(context, scrutinee).probed())
}

/// Whether `value` is a value of one case of some match: a constructor's, a number that is `0` or one past another, a list or bytes with no element or with one ahead, or a literal.
fn is_at_a_case(context: &Context, value: &Term) -> bool {
    matches!(&**value, Subterm::Variant(_))
        || NatSplit::apart(value).is_some()
        || SequenceSplit::apart(value).is_some()
        || (stands_for_itself(context, value) && !matches!(&**value, Subterm::Var(_)))
}

/// Whether `head`, a scrutinee of type `type_`, is a local that comes to nothing but itself: one that stands for nothing, is no `Bool`, and has none but guards at `true` or `false` around it. Only an equation on a term that is the local could answer it, and such a term is of the local's type.
///
/// **Told so that no guard is computed for it.** Reduction puts a local it stops at to every guard that names it, and two guards that each match on it are compared arm by arm to spell the inner one, so a guard that never ends at one case would spend the declaration's budget here, ahead of whatever closes the case.
fn is_itself(context: &Context, head: &Term, type_: &Term) -> bool {
    matches!(&*context.certifier_spelling(head), Subterm::Var(_))
        && !matches!(&**type_, Subterm::Intrinsic(Intrinsic::BoolType))
        && context
            .visible_scrutinee_entries()
            .all(|(_, entry)| matches!(&*entry.value, Subterm::Intrinsic(Intrinsic::Bool(_))))
}

/// The parts `value` holds, at the case it is of, that do not stand for themselves ([`stands_for_itself`]): what keeps a match on it standing ([`known`]).
pub fn called_parts(context: &Context, value: &Term) -> Vec<Term> {
    let parts = match &**value {
        Subterm::Variant(variant) => Some(variant.payload.clone()),
        _ => NatSplit::apart(value)
            .or_else(|| SequenceSplit::apart(value))
            .map(|(_, parts)| parts),
    };

    parts
        .into_iter()
        .flatten()
        .filter(|part| !stands_for_itself(context, part))
        .collect()
}

/// The names the innermost arm around a match on `head` gives the parts of its case, where it is an arm on the same term: `head` as it is written, each `let` read through and no solution. None at all where the case holds no part. A variable a proof made one with another is not that other here: the size order, which reads nothing an index solved, holds the parts of each below that one alone.
///
/// The arm's case is still to be `known`, what the term is known to be ([`known_as`]), so of two arms on it the one in force answers. An arm that was written at its parts gives none, and is not asked ([`name_parts`]). Each name is to be one the arm itself binds, and is to read as a value taken apart or a variable ([`opens`]): over `pack(n: Nat, v: Vect(n))`, `n` solved to `f(k)` is no variable a match on `v` solves, and a second match left standing has one.
///
/// Two occurrences of a term hold levels of their own, and the arm's names are the second's parts only where the two are one instance. So they are held at one ([`hold_at_one_instance`]) for the arm whose names are taken and for no other, and an arm the levels keep them apart from gives none. A universe error reads as two terms.
fn names_around(
    context: &mut Context,
    head: &Term,
    known: &Term,
    apart: impl Fn(&Context, &Term) -> Option<Vec<Term>>,
) -> Option<Vec<Term>> {
    apart(context, known)?;
    let head = context.by_value(&zonk_solved_term_metas(context, head));

    let frames = context.hold_frames();
    for (arm, guard, case) in frames.naming_arms() {
        let guard = context.by_value(&zonk_solved_term_metas(context, guard));
        // Told first by what no level moves, so an arm on another term costs a look at its guard.
        if guard.hash_up_to_universes() != head.hash_up_to_universes() {
            continue;
        }
        let Some(names) = apart(context, case) else {
            continue;
        };
        let case = context.certifier_spelling(case);
        if names.iter().all(|name| {
            is_bound_by(&arm, name) && opens(context, &context.certifier_spelling(name))
        }) && may_be_at_one_instance(context, &case, known).unwrap_or(false)
            && hold_at_one_instance(context, &guard, &head).unwrap_or(false)
        {
            return Some(names);
        }
    }

    None
}

/// What `spelled`, a scrutinee as the certifier is handed it, is known to be where its match stands, spelled so too: a local as what was solved it to, and any other term as what the equation recorded of it as it is written says ([`Context::scrutinee_reduct`]). Nothing is reduced.
///
/// **The equations are asked themselves, whatever the term is headed by.** A reduction asks behind a gate on the name at a term's head ([`KeyHead`](crate::KeyHead)), and an operator's method and a function a field holds have none there: `x + y` matched twice is one term as `List/length(xs)` is.
///
/// The lookup is taken back: an equation answers by holding the two occurrences at one instance, and a match that takes nothing off it asks nothing of the levels they are at.
fn known_as(context: &mut Context, spelled: &Term) -> Term {
    let answered = context.retracting(|context| context.scrutinee_reduct(spelled));

    match answered {
        Some(value) => context.certifier_spelling(&value),
        None => spelled.clone(),
    }
}

/// Whether `name` is a variable the innermost frame of `arm` binds, and none outside it.
fn is_bound_by(arm: &HeldFrames, name: &Term) -> bool {
    matches!(&**name, Subterm::Var(var)
    if var.as_free().is_some_and(|name| {
        arm.binds_locally(name) && !arm.outside().binds_locally(name)
    }))
}

/// Whether a match on `value` reads its case off it as it stands, or solves it: what stands for itself ([`stands_for_itself`]), a constructor's node, a successor, or a list or bytes whose front is written.
fn opens(context: &Context, value: &Term) -> bool {
    stands_for_itself(context, value)
        || value_former(value)
        || NatSplit::predecessor(value).is_some()
        || !matches!(FreeMonoid::List.uncons((**value).clone()), Layer::Stuck(_))
}

/// Whether `part` may stand wherever an arm's name for it stood: a variable no arm around it solved, which a later match solves in the name's place, or a literal, no element or a constructor that holds nothing, which reading computes nothing of. An expression may not: over `pack(n: Nat, v: Vect(n))`, `n` read as `f(k)` is no variable a match on `v` solves, and what is written once would be computed at each place that reads it. Nor may a list with elements, literals though they be: what is written once would be written out at each of those places, as long as it is.
fn stands_for_itself(context: &Context, part: &Term) -> bool {
    match &**part {
        Subterm::Var(var) => var.as_free().is_some(),
        Subterm::Intrinsic(
            Intrinsic::Bool(_)
            | Intrinsic::Int(_)
            | Intrinsic::Flt(_)
            | Intrinsic::Byte(_)
            | Intrinsic::Bytes(_),
        ) => true,
        Subterm::Intrinsic(Intrinsic::Nat(nat)) => nat.to_natural().is_some(),
        Subterm::Intrinsic(Intrinsic::List { items, .. }) => items.is_empty(),
        _ => constructed(context, part).is_some_and(|(family, tag)| {
            context
                .induct_decl(&family)
                .and_then(|family| family.payload_plicities(&tag))
                .is_some_and(|payload| payload.is_empty())
        }),
    }
}

/// Read each of `labels`, the binders of the arm a known scrutinee takes, as its part among `parts` ([`known`]), in the arm's frame once it is open. A name the arm's index equations solved is left, and so is one a part was solved to, which is that part already.
///
/// The arm, at `case` of a match on `head`, is then said to be at the case its parts make: the match is written at them, so what it is rebuilt as binds none of `labels`, and a match inside takes no name off it ([`names_around`]).
fn name_parts(
    context: &mut Context,
    (head, case): (&Term, &Term),
    labels: &[Free],
    parts: &[Term],
) {
    let named = labels
        .iter()
        .zip(parts)
        .filter_map(|(label, part)| {
            let name = Term::free_var(label);
            let part = context.certifier_spelling(part);
            let open = context.certifier_spelling(&name) == name;

            (open && part != name).then_some((*label, part))
        })
        .collect::<Vec<_>>();
    context.refine_solved(&named);
    context.open_arm_at_parts(head, &at_parts(case, labels, parts));
}

/// `body`, the arm typed under `labels`, at the parts its scrutinee is known to hold: what the match is rebuilt as.
///
/// Closed over the names and opened at the parts, which reaches the spine of a hole the arm leaves, where a substitution does not ([`Term::substitute`]): a pair at a type nothing has settled yet waits as such a hole, and its solution names what the arm did.
fn at_parts(body: &Term, labels: &[Free], parts: &[Term]) -> Term {
    let labels = labels.iter().collect::<Vec<_>>();
    let parts = parts.iter().collect::<Vec<_>>();

    Scope::close(Many(labels.len()), &labels, body.clone()).open(&parts)
}

/// The arm at `value` of a match on `head`, in a frame of its own: `body` opens it and answers it, and says in the reason it is handed where the scrutinee's indices rule the arm out. An error is reported as one in a dead arm where something says the arm is never taken, and as one whose report ran out where asking spent its allowance. One that stands on other frames than the arm's is no error of the arm: a row reached at several cases is typed by a walk of its own, and its refusal leaves through the first of them. Nothing is asked of an arm while a claim is taken apart: no reader wrote its match, and the claim's own refusal is what is told. The arm's own guard is asked once the frame has closed, since the arm's equation answers for the guard inside it ([`refuted_guard`]); a guard around the arm is asked before, since what contradicts that one is what the arm solved ([`contradicted_guard`]).
fn in_arm<R>(
    context: &mut Context,
    head: &Term,
    value: &Term,
    body: impl FnOnce(&mut Context, &mut Option<Rc<DeadArm>>) -> Result<R, Error>,
) -> Result<R, Error> {
    let mut ruled_out = None;
    let mut around = Ok(None);
    let mut told = None;
    let answered = context.with_frame(|context| {
        let answered = body(context, &mut ruled_out);
        if let Err(error) = &answered
            && context.splitting().is_none()
        {
            let arm = context.hold_frames();
            told = error.told_of(&arm);
            if told.is_some() && ruled_out.is_none() {
                around = context.aside(DEAD_ARM_ALLOWANCE, |context| {
                    contradicted_guard(context, &arm)
                });
            }
        }

        answered
    });

    answered.map_err(|error| {
        let Some(told) = told else {
            return error;
        };
        let dead = match ruled_out {
            Some(dead) => Ok(Some(dead)),
            None => around.and_then(|around| {
                let own = context.aside(DEAD_ARM_ALLOWANCE, |context| {
                    refuted_guard(context, head, value)
                })?;

                Ok(own.or(around).map(Rc::new))
            }),
        };
        match dead {
            Ok(Some(dead)) => error.in_dead_arm(told, &dead),
            Ok(None) => error,
            // An error that names a guard too long to compute has said already that the budget is why it may leave something out.
            Err(_spent) if error.is_exhausted() => error,
            Err(_spent) => error.ran_out(),
        }
    })
}

/// Whether `goal` is stated, which is how a match elaboration built is told from one it was handed: a rebuilt match holds the type it was checked at, and a conjunction's holds `Bool`, where lowering, the matrix and a derivation leave a hole. No source that is elaborated has a place to write one: Curios/Core's text does, and the certifier alone judges it.
fn states_its_goal(goal: &Lowered) -> bool {
    !matches!(&**goal, Node::Core(Subterm::Metavar(metavar)) if metavar.is_hole())
}

/// Whether a match at `goal` is taken as elaboration built it: it states its goal, and no arm around it is read again without the steps that goal was said beneath ([`Context::reading_again`]).
fn stands_as_built(context: &Context, goal: &Lowered) -> bool {
    states_its_goal(goal) && !context.is_reading_again()
}

/// The arm of a match elaboration built, `written` at the written `goal`, which is `result` elaborated: `None` where the match was not built, where an arm around it is read again, which a part of may be left out of ([`Context::reading_again`]), and where, outside an oracle, the arm or the goal holds an unsolved metavariable, which an arm left unchecked would leave to nothing.
fn as_built(context: &Context, goal: &Lowered, result: &Term, written: &Lowered) -> Option<Term> {
    if !stands_as_built(context, goal) {
        return None;
    }
    let arm = written.core()?;
    let open = arm.metavars().into_iter().chain(result.metavars());

    (context.in_oracle() || context.unsolved_among(open).is_empty()).then_some(arm)
}

/// What `check` answers of the arm `written` of a match at `goal`, or the arm as it was built ([`as_built`]) where it was refused and is never taken, which `dead` says with the arm's frame closed: the certifier's rule, which types no arm a reduction never takes.
///
/// A type the elaborator derived puts a value where a variable stood, so an arm typed under an equation over the variable is met where nothing records it. An arm a reader wrote is no such arm and stays refused. A spent budget, a question that would have waited and a read of a declaration withheld or unfinished are no refusals of the arm, and are handed on.
///
/// Asked again once what the check solved is undone, so the answer rests on nothing a refused arm solved.
fn or_as_built<T>(
    context: &mut Context,
    [goal, written]: [&Lowered; 2],
    result: &Term,
    check: impl FnOnce(&mut Context) -> Result<T, Error>,
    dead: impl Fn(&mut Context) -> Result<bool, Error>,
    rebuild: impl FnOnce(Term) -> T,
) -> Result<T, Error> {
    let Some(arm) = as_built(context, goal, result, written) else {
        return check(context);
    };
    let checked = context.kept_where(
        |context| match check(context) {
            Err(error) if refuses_the_arm(&error) && dead(context)? => Ok(Err(error)),
            checked => checked.map(Ok),
        },
        Result::is_ok,
    )?;

    match checked {
        Ok(checked) => Ok(checked),
        // The refusal may be that of a problem that stood before the arm was checked and that a solution of the arm's woke: it waits again once the arm is undone, and is refused where it is retried.
        Err(refusal) => match dead(context)? {
            true => Ok(rebuild(arm)),
            false => Err(refusal),
        },
    }
}

/// Whether `error` judges the arm it was raised in. A case that is not shown does not: what the facts say was searched for a contradiction already.
fn refuses_the_arm(error: &Error) -> bool {
    error.refusal().is_none()
        && !error.is_undecided()
        && !matches!(
            error.raised(),
            Error::Poisoned | Error::Unfinished | Error::CaseNotShown
        )
}

/// Whether a guard says the arm at `value` of a match on `head` is never taken: its own, or one around it, asked in a frame opened again as the arm's was. It is the declaration's verdict that asks, on the declaration's budget, so a guard that spends it is the refusal.
fn guarded_out(context: &mut Context, head: &Term, value: &Term) -> Result<bool, Error> {
    if refuted_guard(context, head, value)?.is_some() {
        return Ok(true);
    }

    context.with_frame(|context| {
        enter_value_case(context, head, value)?;
        let arm = context.hold_frames();

        Ok(contradicted_guard(context, &arm)?.is_some())
    })
}

/// A `Nat` case split with its scrutinee and its result resolved: `0` and `predecessor + 1`.
pub struct NatSplit {
    head: Term,
    stands: Term,
    goal: Term,
    /// Which case the scrutinee is known to be at, with the predecessor it is one past ([`known`]).
    known: Option<Known<Front>>,
}

impl NatSplit {
    pub fn resolve(
        context: &mut Context,
        scrutinee: Scrutinee,
        goal: &Lowered,
        mode: &Mode,
    ) -> Result<Self, Error> {
        let stands = scrutinee.stands.clone();
        let uncovered = scrutinee.uncovered;
        let (head, type_) = scrutinee.of_intrinsic(context, IntrinsicHead::Nat)?;

        let goal = resolve_goal(context, goal, mode)?;

        let known = known(
            context,
            [&head, &stands, &type_],
            uncovered,
            |_, natural| Self::apart(natural),
        )?;

        Ok(Self {
            known,
            head,
            stands,
            goal,
        })
    }

    /// What `natural` is one past, as it stands: a literal's predecessor, what an arm's case is one past, or what a sum with the literal `1` adds it to.
    fn predecessor(natural: &Term) -> Option<Vec<Term>> {
        let predecessor = match &**natural {
            Subterm::Intrinsic(Intrinsic::NatAdd(predecessor, one))
                if Nat::peel_succ(one).is_some_and(|rest| Nat::is_zero(&rest)) =>
            {
                predecessor.clone()
            }
            _ => Nat::peel_succ(natural)?,
        };

        Some(vec![predecessor])
    }

    /// `natural` as one of the two cases, as it stands.
    fn apart(natural: &Term) -> Option<(Front, Vec<Term>)> {
        match Self::predecessor(natural) {
            Some(predecessor) => Some((Front::Cons, predecessor)),
            None => Nat::is_zero(natural).then(|| (Front::Empty, Vec::new())),
        }
    }

    /// Whether the arm at `case` may be left to no row, the number being known to be at the other.
    pub fn leaves_out(&self, case: Front) -> bool {
        Known::leaves_out(&self.known, &case)
    }

    /// The value of the case `0`.
    fn zero_value() -> Term {
        Subterm::Intrinsic(Intrinsic::Nat(Nat::new(0usize))).into()
    }

    /// The value of the case `predecessor + 1`: a successor, as reduction leaves one, and no sum, so that the case and what a term comes to are one spelling, but for a case inside a case, whose two successors reduction makes one.
    fn successor_value(predecessor: &Free) -> Term {
        Term::intrinsic(Intrinsic::Nat(Nat::Succ(
            Natural::one(),
            Term::free_var(predecessor),
        )))
    }

    /// The case `0`: `body` is handed the type the arm is typed at, in the frame it is typed in, and answers the arm. The scrutinee is refined to the case (as `Bool`/`Switch` do), so a hypothesis whose type mentions it reduces at the arm's value with no hand-written convoy.
    pub fn zero(
        &self,
        context: &mut Context,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let value = Self::zero_value();
        let elsewhere = Known::elsewhere(&self.known, &Front::Empty);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &value,
            &[],
            elsewhere,
            body,
        )
    }

    /// The case `predecessor + 1`, under the binder it opens.
    pub fn successor(
        &self,
        context: &mut Context,
        predecessor: &Free,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let natural = Term::intrinsic(Intrinsic::NatType);
        let value = Self::successor_value(predecessor);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &value,
            &[(predecessor, &natural)],
            Known::elsewhere(&self.known, &Front::Cons),
            |context, expected| {
                if let Some(Known {
                    case: Front::Cons,
                    parts,
                    ..
                }) = &self.known
                {
                    name_parts(
                        context,
                        (&self.head, &value),
                        slice::from_ref(predecessor),
                        parts,
                    );
                }

                body(context, expected)
            },
        )
    }

    /// The match's own type: the result at the scrutinee as it stands.
    pub fn result_type(&self) -> Term {
        self.goal.clone()
    }

    /// The match over the two arms, the second closed over the binder it was entered under, or the arm of the case the scrutinee is known to be at, the second at the predecessor it is known by. An arm it is known not to be at may be none ([`NatSplit::leaves_out`]).
    pub fn rebuild(
        &self,
        context: &mut Context,
        zero: Option<Term>,
        predecessor: &Free,
        successor: Option<Term>,
    ) -> Result<(Term, Term), Error> {
        let result_type = self.goal.clone();
        let own = self.known.as_ref().and_then(Known::apart);
        if let Some(known) = self.known.as_ref().filter(|_| own.is_none()) {
            let taken = match known.case {
                Front::Empty => zero.expect(LEFT_OUT),
                Front::Cons => at_parts(
                    &successor.expect(LEFT_OUT),
                    slice::from_ref(predecessor),
                    &known.parts,
                ),
            };
            return Ok((known.rebuilt(taken), result_type));
        }
        let successor = successor.expect(LEFT_OUT);
        let (head, zero, successor) = match own {
            None => (self.stands.clone(), zero.expect(LEFT_OUT), successor),
            Some(own) => (
                own.head(),
                own.ruled_out(&self.goal),
                own.taken(
                    context,
                    (
                        &[(*predecessor, Term::intrinsic(Intrinsic::NatType))],
                        &Self::successor_value(predecessor),
                    ),
                    &self.goal,
                    successor,
                )?,
            ),
        };
        let matched = Subterm::Match(Match {
            head,
            goal: self.goal.clone(),
            // `Nat` is the free monoid on one payload-less generator: its cons arm binds just the predecessor, so the carrier is `Nat` and the head is absent.
            cases: Cases::FreeMonoid {
                carrier: Carrier::Nat {
                    empty_case: zero,
                    cons_case: Scope::close(One, &[predecessor], successor),
                },
            },
        })
        .into();

        Ok((applied(own, matched), result_type))
    }
}

fn elaborate_nat_match(
    context: &mut Context,
    scrutinee: Scrutinee,
    goal: &Lowered,
    zero_case: &Lowered,
    succ_case: &Scope<One, Lowered, WrittenPlace>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let split = NatSplit::resolve(context, scrutinee, goal, &mode)?;
    let value = NatSplit::zero_value();
    let zero = or_as_built(
        context,
        [goal, zero_case],
        &split.goal,
        |context| {
            split.zero(context, |context, expected| {
                check_as(context, zero_case, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &value),
        |arm| arm,
    )?;

    let predecessor = context.fresh_from(succ_case.label(0));
    let body = succ_case.open(&[&Lowered::free_var(&predecessor)]);
    let value = NatSplit::successor_value(&predecessor);
    let successor = or_as_built(
        context,
        [goal, &body],
        &split.goal,
        |context| {
            split.successor(context, &predecessor, |context, expected| {
                check_as(context, &body, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &value),
        |arm| arm,
    )?;

    split.rebuild(context, Some(zero), &predecessor, Some(successor))
}

/// The sequences a case split takes apart into the empty one and an atom ahead of a tail.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Sequence {
    List,
    Bytes,
}

/// What a sequence's cases are built from: a list's element type, read off the scrutinee's type, or nothing for `Bytes`.
enum Atoms {
    List { element: Term },
    Bytes,
}

/// A case split of a list or a packed sequence with its scrutinee and its result resolved: the empty case, and an atom ahead of a tail.
pub struct SequenceSplit {
    head: Term,
    stands: Term,
    head_type: Term,
    atoms: Atoms,
    goal: Term,
    /// Which case the scrutinee is known to be at, with its first element and what follows it ([`known`]).
    known: Option<Known<Front>>,
}

impl SequenceSplit {
    pub fn resolve(
        context: &mut Context,
        sequence: Sequence,
        scrutinee: Scrutinee,
        goal: &Lowered,
        mode: &Mode,
    ) -> Result<Self, Error> {
        let stands = scrutinee.stands.clone();
        let uncovered = scrutinee.uncovered;
        let (head, head_type, atoms) = match sequence {
            // `List` carries an element type the eliminator must read off the scrutinee (unlike `Nat`, whose carrier is parameterless) — its type must be `List(elem)`.
            Sequence::List => {
                let Scrutinee {
                    term: head,
                    written,
                    type_: head_type,
                    ..
                } = scrutinee;
                // A type nothing has decided yet is held to a list, as [`Scrutinee::of_intrinsic`] holds one to its carrier, of an element type left to what pins it.
                let head_type = match stuck_on_metavar(context, &head_type) {
                    true => {
                        let slot = Lowered::hole(context.mint_metavar());
                        let element = check_is_sort(context, &slot)?.0;
                        let list: Term = Subterm::Intrinsic(Intrinsic::ListType(element)).into();
                        expect(context, &embed(&head), &head_type, &list)?;

                        list
                    }
                    false => head_type,
                };
                let element = match &*head_type {
                    Subterm::Intrinsic(Intrinsic::ListType(element)) => element.clone(),
                    _ => {
                        return Err(refused_scrutinee(
                            context,
                            [&head, &written, &head_type],
                            |type_| matches!(type_, Subterm::Intrinsic(Intrinsic::ListType(_))),
                            Error::not_list_type,
                        ));
                    }
                };

                (head, head_type, Atoms::List { element })
            }
            // `Bytes` is a parameterless carrier (like `Nat`/`Bool`), so the scrutinee's type is just `Bytes` — no element type to read off the head as `List` needs.
            Sequence::Bytes => {
                let (head, head_type) = scrutinee.of_intrinsic(context, IntrinsicHead::Bytes)?;

                (head, head_type, Atoms::Bytes)
            }
        };
        let goal = resolve_goal(context, goal, mode)?;

        let known = known(
            context,
            [&head, &stands, &head_type],
            uncovered,
            |_, sequence| Self::apart(sequence),
        )?;

        Ok(Self {
            known,
            head,
            stands,
            head_type,
            atoms,
            goal,
        })
    }

    /// `sequence` as one of the two cases, as it stands.
    fn apart(sequence: &Term) -> Option<(Front, Vec<Term>)> {
        match FreeMonoid::List.uncons((**sequence).clone()) {
            Layer::Empty => Some((Front::Empty, Vec::new())),
            Layer::Cons {
                head: Some(first),
                tail,
            } => Some((Front::Cons, vec![first, tail])),
            Layer::Cons { head: None, .. } | Layer::Stuck(_) => None,
        }
    }

    /// Whether the arm at `case` may be left to no row, the sequence being known to be at the other.
    pub fn leaves_out(&self, case: Front) -> bool {
        Known::leaves_out(&self.known, &case)
    }

    /// The empty case's value.
    fn empty_value(&self) -> Term {
        Subterm::Intrinsic(match &self.atoms {
            Atoms::List { element } => Intrinsic::List {
                element: element.clone(),
                items: vec![].into(),
            },
            Atoms::Bytes => Intrinsic::Bytes(Binary::empty()),
        })
        .into()
    }

    /// The value of the case of `atom` ahead of `tail`, behind the atom's type.
    fn cons_value(&self, [atom, tail]: &[Free; 2]) -> (Term, Term) {
        match &self.atoms {
            Atoms::List { element } => {
                // The cons value `head :: tail`, encoded as the monoid operation on a singleton and the tail (no separate prepend intrinsic).
                let value = Subterm::Intrinsic(Intrinsic::ListConcat {
                    element: element.clone(),
                    operands: vec![
                        Subterm::Intrinsic(Intrinsic::List {
                            element: element.clone(),
                            items: vec![Term::free_var(atom)].into(),
                        })
                        .into(),
                        Term::free_var(tail),
                    ],
                });

                (element.clone(), value.into())
            }
            Atoms::Bytes => {
                let atom_type = Subterm::Intrinsic(Intrinsic::ByteType);
                // The cons value `head :: tail`, encoded as the monoid operation on the singleton `[head]` and the tail. A `Bytes` literal holds only concrete bytes, so the singleton of the symbolic byte `head` is `append(0x[], head)` (an atom appended to the empty packed sequence), not a literal run.
                let singleton: Term = Subterm::Intrinsic(Intrinsic::BytesAppend {
                    bytes: Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())).into(),
                    element: Term::free_var(atom),
                })
                .into();
                let value = Subterm::Intrinsic(Intrinsic::BytesConcat {
                    operands: vec![singleton, Term::free_var(tail)],
                });

                (atom_type.into(), value.into())
            }
        }
    }

    /// The empty case: `body` is handed the type the arm is typed at, in the frame it is typed in, and answers the arm. The scrutinee is refined to the case (as `Bool`/`Switch` do), so a hypothesis whose type mentions it reduces at the arm's value with no hand-written convoy.
    pub fn empty(
        &self,
        context: &mut Context,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let value = self.empty_value();
        let elsewhere = Known::elsewhere(&self.known, &Front::Empty);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &value,
            &[],
            elsewhere,
            body,
        )
    }

    /// The case of an atom ahead of a tail, under the two binders it opens.
    pub fn cons(
        &self,
        context: &mut Context,
        binders: &[Free; 2],
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let [atom, tail] = binders;
        let (atom_type, value) = self.cons_value(binders);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &value,
            &[(atom, &atom_type), (tail, &self.head_type)],
            Known::elsewhere(&self.known, &Front::Cons),
            |context, expected| {
                if let Some(Known {
                    case: Front::Cons,
                    parts,
                    ..
                }) = &self.known
                {
                    name_parts(context, (&self.head, &value), binders, parts);
                }

                body(context, expected)
            },
        )
    }

    /// The match's own type: the result at the scrutinee as it stands.
    pub fn result_type(&self) -> Term {
        self.goal.clone()
    }

    /// The match over the two arms, the second closed over the binders it was entered under, or the arm of the case the scrutinee is known to be at, the second at the parts it is known to hold. An arm it is known not to be at may be none ([`SequenceSplit::leaves_out`]).
    pub fn rebuild(
        &self,
        context: &mut Context,
        empty: Option<Term>,
        binders: &[Free; 2],
        cons: Option<Term>,
    ) -> Result<(Term, Term), Error> {
        let result_type = self.goal.clone();
        let own = self.known.as_ref().and_then(Known::apart);
        if let Some(known) = self.known.as_ref().filter(|_| own.is_none()) {
            let taken = match known.case {
                Front::Empty => empty.expect(LEFT_OUT),
                Front::Cons => at_parts(&cons.expect(LEFT_OUT), binders, &known.parts),
            };
            return Ok((known.rebuilt(taken), result_type));
        }
        let cons = cons.expect(LEFT_OUT);
        let (head, empty, cons) = match own {
            None => (self.stands.clone(), empty.expect(LEFT_OUT), cons),
            Some(own) => (own.head(), own.ruled_out(&self.goal), {
                let (atom_type, value) = self.cons_value(binders);
                own.taken(
                    context,
                    (
                        &[
                            (binders[0], atom_type),
                            (binders[1], self.head_type.clone()),
                        ],
                        &value,
                    ),
                    &self.goal,
                    cons,
                )?
            }),
        };
        let [atom, tail] = binders;
        let cons_case = Scope::close(Two, &[atom, tail], cons);
        let carrier = match &self.atoms {
            Atoms::List { element } => Carrier::List {
                elem: element.clone(),
                empty_case: empty,
                cons_case,
            },
            Atoms::Bytes => Carrier::Bytes {
                empty_case: empty,
                cons_case,
            },
        };
        let matched = Subterm::Match(Match {
            head,
            goal: self.goal.clone(),
            cases: Cases::FreeMonoid { carrier },
        })
        .into();

        Ok((applied(own, matched), result_type))
    }
}

fn elaborate_list_match(
    context: &mut Context,
    scrutinee: Scrutinee,
    goal: &Lowered,
    empty_case: &Lowered,
    cons_case: &Scope<Two, Lowered, WrittenPlace>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    elaborate_sequence_match(
        context,
        Sequence::List,
        scrutinee,
        goal,
        (empty_case, cons_case),
        mode,
    )
}

fn elaborate_bytes_match(
    context: &mut Context,
    scrutinee: Scrutinee,
    goal: &Lowered,
    cases: (&Lowered, &Scope<Two, Lowered, WrittenPlace>),
    mode: Mode,
) -> Result<(Term, Term), Error> {
    elaborate_sequence_match(context, Sequence::Bytes, scrutinee, goal, cases, mode)
}

/// A case split of a list or a packed sequence written one level deep: each arm is its lowered body, checked.
fn elaborate_sequence_match(
    context: &mut Context,
    sequence: Sequence,
    scrutinee: Scrutinee,
    goal: &Lowered,
    (empty_case, cons_case): (&Lowered, &Scope<Two, Lowered, WrittenPlace>),
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let split = SequenceSplit::resolve(context, sequence, scrutinee, goal, &mode)?;
    let value = split.empty_value();
    let empty = or_as_built(
        context,
        [goal, empty_case],
        &split.goal,
        |context| {
            split.empty(context, |context, expected| {
                check_as(context, empty_case, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &value),
        |arm| arm,
    )?;

    let binders = [
        context.fresh_from(cons_case.label(0)),
        context.fresh_from(cons_case.label(1)),
    ];
    let [atom, tail] = &binders;
    let body = cons_case.open(&[&Lowered::free_var(atom), &Lowered::free_var(tail)]);
    let (_, value) = split.cons_value(&binders);
    let cons = or_as_built(
        context,
        [goal, &body],
        &split.goal,
        |context| {
            split.cons(context, &binders, |context, expected| {
                check_as(context, &body, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &value),
        |arm| arm,
    )?;

    split.rebuild(context, Some(empty), &binders, Some(cons))
}

/// A dispatch with its scrutinee and its result resolved: a case for each literal written, and the default any other value takes.
pub struct SwitchSplit {
    head: Term,
    stands: Term,
    /// The value its author matches on ([`Scrutinee`]).
    subject: Term,
    goal: Term,
    carrier: IntrinsicHead,
    /// The literal the scrutinee is known to be ([`known`]).
    known: Option<Known<Term>>,
}

impl SwitchSplit {
    /// The dispatch on `scrutinee` held to `carrier`, its keys' type: a natural's, an integer's or a byte's.
    pub fn resolve(
        context: &mut Context,
        scrutinee: Scrutinee,
        carrier: IntrinsicHead,
        goal: &Lowered,
        mode: &Mode,
    ) -> Result<Self, Error> {
        let stands = scrutinee.stands.clone();
        let subject = scrutinee.subject.clone();
        let uncovered = scrutinee.uncovered;
        let (head, type_) = scrutinee.of_intrinsic(context, carrier)?;

        let goal = resolve_goal(context, goal, mode)?;

        let known = known(
            context,
            [&head, &stands, &type_],
            uncovered,
            |context, value| {
                let literal =
                    stands_for_itself(context, value) && !matches!(&**value, Subterm::Var(_));

                literal.then(|| (value.clone(), Vec::new()))
            },
        )?;

        Ok(Self {
            known,
            head,
            stands,
            subject,
            goal,
            carrier,
        })
    }

    /// The arm among `keys` of the literal the scrutinee is known to be, where it is one of them: what any other value takes may then be left to no row.
    pub fn taken<'k>(&self, keys: &'k Keys) -> Option<&'k Term> {
        let Known { case, .. } = self.known.as_ref()?;

        keys.literals()
            .find(|(literal, _)| literal == case)
            .map(|(_, arm)| arm)
    }

    /// The value its author matches on, which a key it passed is named beside.
    pub fn subject(&self) -> &Term {
        &self.subject
    }

    /// The key the natural `value` spells at this dispatch: the natural at a natural's dispatch, and the byte at a byte's, whose keys a row writes as unsigned numerals and characters alike.
    pub fn key(&self, value: Natural) -> Term {
        match self.carrier {
            IntrinsicHead::Byte => Term::intrinsic(Intrinsic::Byte(
                u8::try_from(&value).expect("a byte's key is a byte"),
            )),
            IntrinsicHead::Nat
            | IntrinsicHead::Int
            | IntrinsicHead::Bool
            | IntrinsicHead::Bytes => Term::intrinsic(Intrinsic::Nat(Nat::new(value))),
        }
    }

    /// The case at `literal`, a key's: `body` is handed the type the arm is typed at, in the frame it is typed in, and answers the arm.
    pub fn arm(
        &self,
        context: &mut Context,
        literal: Term,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let elsewhere = Known::elsewhere(&self.known, &literal);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &literal,
            &[],
            elsewhere,
            body,
        )
    }

    /// What any other value takes, past every one of `keys`. It refines nothing, so it is typed at the result at the scrutinee itself, in a frame where each key's test failed, as the certifier types it (`curios_rules::catch_all_tests`), and is named by its key in `passed`.
    pub fn default(
        &self,
        context: &mut Context,
        keys: &Keys,
        passed: &[Passed],
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        context.with_frame(|context| {
            enter_catch_all(context, &self.head, keys, passed)?;

            body(context, self.goal.clone())
        })
    }

    /// The match's own type: the result at the scrutinee as it stands.
    pub fn result_type(&self) -> Term {
        self.goal.clone()
    }

    /// The match over `keys` and the default, or the arm of the literal the scrutinee is known to be, the default where it is no key. The default may be none where it is one ([`SwitchSplit::taken`]).
    pub fn rebuild(&self, keys: Keys, default: Option<Term>) -> (Term, Term) {
        let result_type = self.goal.clone();
        if let Some(known) = &self.known {
            let taken = match self.taken(&keys) {
                Some(taken) => taken.clone(),
                None => default.expect(LEFT_OUT),
            };
            return (known.rebuilt(taken), result_type);
        }
        let default = default.expect(LEFT_OUT);
        let rebuilt = Subterm::Match(Match {
            head: self.stands.clone(),
            goal: self.goal.clone(),
            cases: Cases::Switch { keys, default },
        })
        .into();

        (rebuilt, result_type)
    }
}

fn elaborate_switch(
    context: &mut Context,
    scrutinee: Scrutinee,
    goal: &Lowered,
    keys: &Keys<Lowered>,
    default: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let carrier = match keys {
        Keys::Nat(_) => IntrinsicHead::Nat,
        Keys::Int(_) => IntrinsicHead::Int,
        Keys::Byte(_) => IntrinsicHead::Byte,
    };
    let split = SwitchSplit::resolve(context, scrutinee, carrier, goal, &mode)?;

    // Elaborating an arm rewrites its body, never its key.
    let keys = keys.try_map_at(|literal, body| {
        or_as_built(
            context,
            [goal, body],
            &split.goal,
            |context| {
                split.arm(context, literal.clone(), |context, expected| {
                    check_as(context, body, mode.at(expected))
                })
            },
            |context| guarded_out(context, &split.head, &literal),
            |arm| arm,
        )
    })?;
    let passed = Passed::of_keys(split.subject(), &keys);
    let default = split.default(context, &keys, &passed, |context, expected| {
        check_as(context, default, mode.at(expected))
    })?;

    Ok(split.rebuild(keys, Some(default)))
}

/// Whether `term`, a match elaboration built at `goal`, stands where `expected` is asked of it: its type held at most to that one, as any term's is ([`expect_as`](crate::expect_as)), and what that requires of the levels required from here on. One that would need a metavariable solved is not held, and one that is not held leaves nothing behind.
fn stands_at_its_goal(
    context: &mut Context,
    term: &Lowered,
    goal: &Term,
    expected: &Expectation,
) -> Result<bool, Error> {
    let solutions = context.solutions_committed();
    let stands = context.kept_where(
        |context| {
            subsume_outcome(
                context,
                goal,
                &expected.type_,
                term.extent(),
                expected.site.as_ref(),
            )
            .probed()
            .map(|outcome| {
                matches!(outcome, Some(Outcome::Converts))
                    && context.solutions_committed() == solutions
            })
        },
        |stands| *stands,
    );

    stands.map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::convert_exhausted(goal.clone(), expected.type_.clone(), refusal)
        })
    })
}

pub fn elaborate_match(
    context: &mut Context,
    m: &Match<Lowered>,
    term: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    // A rebuilt match coming back through re-elaboration is a term of the goal it holds, where lowering's goal is a hole the mode decides. So it is checked at that goal, and its type is held to the one asked of it as any term's is, at most. Elaborating what elaboration built then gives it back, every goal in it as it was typed: conversion compares two goals, with no arm's equation, so a copy that restated one, at another universe or as an arm around it spells it now, would be another term.
    //
    // Where its goal is not held to that type, the match is no term of it: it is checked at that type, and is what the check leaves of it.
    let mode = match mode {
        // The type a goal read again is, where nothing else asks for one.
        Mode::Infer if states_its_goal(&m.goal) && context.is_reading_again() => {
            let (goal, _) = check_is_sort(context, &m.goal)?;

            Mode::Check(Expectation::own(goal))
        }
        mode => mode,
    };
    let stated = stands_as_built(context, &m.goal).then(|| {
        m.goal
            .core()
            .expect("a goal a match states is the type elaboration checked it at")
    });
    let (mode, built) = match (stated, mode) {
        (Some(goal), Mode::Infer) => (Mode::Check(Expectation::own(goal)), term.core()),
        (Some(goal), Mode::Check(expected))
            if goal == expected.type_ || stands_at_its_goal(context, term, &goal, &expected)? =>
        {
            (Mode::Check(expected.at(goal)), term.core())
        }
        (_, mode) => (mode, None),
    };

    let scrutinee = Scrutinee::read(context, &m.head)?;
    let instance = scrutinee.type_.clone();

    // A scrutinee whose type is still open is refused by its eliminator as one of any other type is: the term the scrutinee is has completed what it awaits, so nothing read later gives it a carrier.
    let (rebuilt, type_) =
        context.awaiting(|context| eliminate(context, m, term, mode, scrutinee))?;

    Ok((
        given_back(context, m, built, rebuilt, [&type_, &instance])?,
        type_,
    ))
}

/// What the check of a match at its goal, `type_`, leaves of it: `rebuilt`, and the match as it was `built` where elaboration built it and conversion, asked where the match stands, tells the two apart.
///
/// **So what an arm says of the scrutinee is written into the match only where that leaves it the match it was.** Under an arm on `n` a second match on `n` is the arm it takes, and `k + 1` stands for `n` in the element type of a match on a list and in the instance a match on a proof states. The arm says it to nothing outside the arm, and conversion assumes no case equation, so a type copied into the hidden argument of a call and rebuilt there would be another type than every other copy.
///
/// **What conversion holds one stays rebuilt.** A proof may be typed by the outer arm's names alone, and two proofs of one proposition are one. And what an arm around the whole match says is in force where the two are compared, so under an arm a program wrote a second match is its arm, which may be all that types it. A pair conversion cannot decide yet is not told apart ([`differ`]).
///
/// A lambda in an arm is spelled by the case as well, in the domain it binds, which conversion reads of two lambdas it compares at no type, as it compares two arms.
///
/// **A match in an arm that is read again is no copy** ([`Context::reading_again`]): it was built where steps had solved what its instance is stated at, and nothing outside the arm holds it. It is what its check rebuilds.
///
/// A match in an arm of another is asked of there, under what that arm says, and the outermost is asked of last, under none of it: whatever they rebuilt between them, the outermost is given back whole.
fn given_back(
    context: &mut Context,
    m: &Match<Lowered>,
    built: Option<Term>,
    rebuilt: Term,
    [type_, instance]: [&Term; 2],
) -> Result<Term, Error> {
    let Some(built) = built.filter(|built| *built != rebuilt) else {
        return Ok(rebuilt);
    };
    let apart = differ(context, type_, &built, &rebuilt).map_err(|error| {
        Error::from_reduce(error, |refusal| {
            Error::convert_exhausted(built.clone(), rebuilt.clone(), refusal)
        })
    })?;

    if !apart {
        return Ok(rebuilt);
    }
    // Given back as it was built, the instance it states is typed by nothing here, and a statement the prover rewrote may state one its scrutinee is not at: it is held to the scrutinee's type, as the certifier holds it.
    if let Some(stated) = m.cases.stated().and_then(Lowered::core) {
        expect(context, &m.head, instance, &stated)?;
    }

    Ok(built)
}

/// Elaborate a match over its elaborated scrutinee, by the eliminator its cases name.
fn eliminate(
    context: &mut Context,
    m: &Match<Lowered>,
    term: &Lowered,
    mode: Mode,
    scrutinee: Scrutinee,
) -> Result<(Term, Term), Error> {
    let Match { goal, cases, .. } = m;

    match cases {
        Cases::Bool {
            false_case,
            true_case,
        } => elaborate_bool_match(context, scrutinee, goal, false_case, true_case, mode),
        Cases::Switch { keys, default } => {
            elaborate_switch(context, scrutinee, goal, keys, default, mode)
        }
        // The instance a match states is this elaboration's to write, off the type its scrutinee is elaborated at: one read back is written again.
        Cases::Induct { cases, default, .. } => elaborate_induct_match(
            context,
            InductMatchInput {
                scrutinee,
                goal,
                cases,
                default: default.as_ref(),
                term,
            },
            mode,
        ),
        Cases::FreeMonoid {
            carrier:
                Carrier::Nat {
                    empty_case,
                    cons_case,
                },
        } => elaborate_nat_match(context, scrutinee, goal, empty_case, cons_case, mode),
        Cases::FreeMonoid {
            carrier:
                Carrier::List {
                    empty_case,
                    cons_case,
                    ..
                },
        } => elaborate_list_match(context, scrutinee, goal, empty_case, cons_case, mode),
        Cases::FreeMonoid {
            carrier:
                Carrier::Bytes {
                    empty_case,
                    cons_case,
                },
        } => elaborate_bytes_match(context, scrutinee, goal, (empty_case, cons_case), mode),
    }
}

struct InductMatchInput<'a> {
    scrutinee: Scrutinee,
    goal: &'a Lowered,
    cases: &'a [(Atom, InductArm<Lowered>)],
    default: Option<&'a Lowered>,
    term: &'a Lowered,
}

/// A `Bool` elimination with its scrutinee and its result resolved: the two cases.
pub struct BoolSplit {
    head: Term,
    stands: Term,
    goal: Term,
    /// The truth value the scrutinee is known to be ([`known`]).
    known: Option<Known<bool>>,
}

impl BoolSplit {
    pub fn resolve(
        context: &mut Context,
        scrutinee: Scrutinee,
        goal: &Lowered,
        mode: &Mode,
    ) -> Result<Self, Error> {
        let stands = scrutinee.stands.clone();
        let uncovered = scrutinee.uncovered;
        let (head, _) = scrutinee.of_intrinsic(context, IntrinsicHead::Bool)?;

        let goal = resolve_goal(context, goal, mode)?;

        Self::over(context, [head, stands], goal, uncovered)
    }

    /// The split on `head`, what the rebuilt match stands over beside it, with its result at `goal`, one of its cases left to no arm where `uncovered`.
    fn over(
        context: &mut Context,
        [head, stands]: [Term; 2],
        goal: Term,
        uncovered: bool,
    ) -> Result<Self, Error> {
        let type_ = Term::intrinsic(Intrinsic::BoolType);
        let known = known(
            context,
            [&head, &stands, &type_],
            uncovered,
            |_, value| match &**value {
                Subterm::Intrinsic(Intrinsic::Bool(truth)) => Some((*truth, Vec::new())),
                _ => None,
            },
        )?;

        Ok(Self {
            known,
            head,
            stands,
            goal,
        })
    }

    /// Whether the arm at `case` may be left to no row, the scrutinee being known to be the other.
    pub fn leaves_out(&self, case: bool) -> bool {
        Known::leaves_out(&self.known, &case)
    }

    /// This split where the binders `names` of its scrutinee are `stands`, its result is `goal`, and a case is left to no arm where `uncovered`: the split of a row typed once, opened at a leaf the row reaches, where more may be known of the scrutinee.
    pub fn opened(
        &self,
        context: &mut Context,
        names: &[Free],
        stands: &[Term],
        goal: Term,
        uncovered: bool,
    ) -> Result<Self, Error> {
        let names = names.iter().collect::<Vec<_>>();
        let stands = stands.iter().collect::<Vec<_>>();
        let opened =
            |term: &Term| Scope::close(Many(names.len()), &names, term.clone()).open(&stands);

        let over = [&self.head, &self.stands].map(opened);

        Self::over(context, over, goal, uncovered)
    }

    /// The case at `value`: `body` is handed the type the arm is typed at, in the frame it is typed in, and answers the arm.
    pub fn arm(
        &self,
        context: &mut Context,
        value: bool,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        let literal: Term = Subterm::Intrinsic(Intrinsic::Bool(value)).into();
        let elsewhere = Known::elsewhere(&self.known, &value);

        split_arm(
            context,
            &self.head,
            &self.goal,
            &literal,
            &[],
            elsewhere,
            body,
        )
    }

    /// The match's own type: the result at the scrutinee as it stands.
    pub fn result_type(&self) -> Term {
        self.goal.clone()
    }

    /// The match over the two arms, or the arm of the truth value the scrutinee is known to be. An arm it is known not to be at may be none ([`BoolSplit::leaves_out`]).
    pub fn rebuild(&self, false_case: Option<Term>, true_case: Option<Term>) -> (Term, Term) {
        let result_type = self.goal.clone();
        if let Some(known) = &self.known {
            let taken = match known.case {
                false => false_case,
                true => true_case,
            };
            return (known.rebuilt(taken.expect(LEFT_OUT)), result_type);
        }
        let (false_case, true_case) = (false_case.expect(LEFT_OUT), true_case.expect(LEFT_OUT));
        let rebuilt = Subterm::Match(Match {
            head: self.stands.clone(),
            goal: self.goal.clone(),
            cases: Cases::Bool {
                false_case,
                true_case,
            },
        })
        .into();

        (rebuilt, result_type)
    }
}

/// `op`, `&&` or `||`, at `Bool`: the match on `head`, the first operand, that answers `settles` where `head` comes out as that and `rest`, the second operand, where it does not. `rest` is read in that arm, so it knows what `head` came out as.
///
/// **It is the match whatever is known of `head`.** A match a program writes is its arm where its scrutinee is known ([`Known`]). Were this one so, the second `x` of `x && x && y`, read where `x` holds, would leave `y` alone there, and `Bool/and/second(x, x && y, h)`, whose `x && y` is read where nothing is known of `x`, would be a lemma of another term.
///
/// **An error in `rest` is told as it stands**, and not as one in an arm never taken ([`in_arm`]), which its reader wrote none of. A bound given up there is told as one of a right side never read, where `head` always settles the operator ([`DeadArm::told_after`]).
pub fn connective(
    context: &mut Context,
    op: InfixOp,
    head: &Term,
    settles: bool,
    rest: impl FnOnce(&mut Context) -> Result<Term, Error>,
) -> Result<Term, Error> {
    let truth = |value: bool| Term::intrinsic(Intrinsic::Bool(value));
    let stands = zonk_solved_term_metas(context, head);
    let read = read_through_unnamed(context, &stands);
    let rest = context.with_frame(|context| {
        context.open_right_side(op);
        enter_value_case(context, &read, &truth(!settles))?;

        rest(context)
    })?;
    let [false_case, true_case] = match settles {
        true => [rest, truth(true)],
        false => [truth(false), rest],
    };

    Ok(Subterm::Match(Match {
        head: stands,
        goal: Term::intrinsic(Intrinsic::BoolType),
        cases: Cases::Bool {
            false_case,
            true_case,
        },
    })
    .into())
}

fn elaborate_bool_match(
    context: &mut Context,
    scrutinee: Scrutinee,
    goal: &Lowered,
    false_case: &Lowered,
    true_case: &Lowered,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let split = BoolSplit::resolve(context, scrutinee, goal, &mode)?;
    let [no, yes] = [false, true].map(|value| Term::intrinsic(Intrinsic::Bool(value)));

    let false_case = or_as_built(
        context,
        [goal, false_case],
        &split.goal,
        |context| {
            split.arm(context, false, |context, expected| {
                check_as(context, false_case, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &no),
        |arm| arm,
    )?;

    let true_case = or_as_built(
        context,
        [goal, true_case],
        &split.goal,
        |context| {
            split.arm(context, true, |context, expected| {
                check_as(context, true_case, mode.at(expected))
            })
        },
        |context| guarded_out(context, &split.head, &yes),
        |arm| arm,
    )?;

    Ok(split.rebuild(Some(false_case), Some(true_case)))
}

/// Whether a proposition may be matched into data: it declares one constructor, and that constructor's index targets pin every payload binder (matching a value against a target recovers the binder, as `Eq`'s `refl(z) : (z, z)` recovers `z`), decided by the walk both checkers share. Occurrence is not determination: `blur(a)` mentions `a` and pins nothing, since `blur` need not be injective. A payload that is a proof is not excused, since the arm would be handed the proof the match was given; and a second constructor the scrutinee's indices rule out is one the certifier counts all the same.
fn singleton_eliminable(
    context: &mut Context,
    name: &Global,
    universes: &Universes,
    params: &[Term],
) -> Result<bool, Error> {
    let Some(payload) = sole_payload(context, name, universes, params)? else {
        return Ok(false);
    };

    // Open the payload telescope under fresh binders; the terminal's indices are the constructor's targets.
    let mut binders: Vec<Free> = Vec::new();
    let mut cursor = payload.cursor();
    while cursor.entry().is_some() {
        binders.push(cursor.advance_fresh(|hint| context.fresh(hint)));
    }
    let terminal = cursor.body().expect("a cursor past every entry");

    Ok(wholly_pinned(&binders, &terminal))
}

/// What the one constructor the family `name` declares holds, over the index targets it ends in, or `None` where it declares none or several.
fn sole_payload(
    context: &Context,
    name: &Global,
    universes: &Universes,
    params: &[Term],
) -> Result<Option<Telescope<Vec<Term>>>, Error> {
    let family = context
        .induct_decl(name)
        .expect("a family a match takes apart is declared");
    let payload = match family.constructors().as_slice() {
        [(tag, _)] => family.at(universes).payload(tag, params),
        _ => None,
    };

    Ok(payload.transpose()?)
}

/// A scrutinee bound once more at the type it has where its match stands ([`Scrutinee::named_above`]), as a reader's `let` binds one: its arm types the scrutinee as its case, and this name keeps what the type it was declared at states.
pub struct SecondName {
    pub binder: Free,
    /// The type the scrutinee has where the match stands.
    pub type_: Term,
    /// The scrutinee.
    pub value: Term,
}

/// A nominal elimination with its scrutinee and its result resolved: the family the scrutinee's type is an instance of, at its parameters and its indices, and the result each arm is typed at a case of.
///
/// The intrinsic eliminator's typing rule. Arm binders are typed directly from the constructor's registry telescope instantiated at the scrutinee type's parameters — no projections from a stuck payload — and each arm's written binders are aligned to that telescope's marks, a hidden payload left out bound all the same.
///
/// Each arm checks against the goal at *that case's* target indices, its variable indices and scrutinee standing for the case, the whole match types at the goal itself, and a catch-all default — which binds nothing and refines no index — checks at the goal too.
pub struct NominalSplit {
    head: Term,
    /// What the rebuilt match stands over ([`Scrutinee`]).
    stands: Term,
    head_type: Term,
    name: Global,
    universes: Universes,
    params: Vec<Term>,
    /// The scrutinee's indices, each reduced where the match stands.
    actual_indices: Vec<Term>,
    /// The goal, and the match's own type.
    goal: Term,
    /// Whether the scrutinee's family is a proposition.
    proposition: bool,
    /// Whether it is one whose one constructor has every payload pinned: the only kind a match may take into data once it has an arm, and the kind whose arms are written over what their equations state.
    pinned: bool,
    /// The constructor the scrutinee is known to be a value of, with the parts it holds ([`NominalSplit::learn`]).
    known: Option<Known<Atom>>,
    /// The function the match is written as the body of, where it is ([`NominalSplit::written_as_a_function`]).
    convoy: Option<Convoy>,
    /// The name bound above the match that keeps the type the scrutinee was declared at, where one is ([`Scrutinee::named_above`]).
    kept: Option<Term>,
    /// What the function a proof is handed to takes of its indices ([`WrittenAhead::Handed`]).
    told: Vec<Equated>,
}

impl NominalSplit {
    /// `vacuous` says the match writes no arm and no default, which is how a scrutinee of no nominal type is refused.
    pub fn resolve(
        context: &mut Context,
        scrutinee: Scrutinee,
        goal: &Lowered,
        mode: &Mode,
        vacuous: bool,
    ) -> Result<Self, Error> {
        let Scrutinee {
            term: head,
            stands,
            written,
            type_: head_type,
            kept,
            told,
            ..
        } = scrutinee;

        let (name, universes, params, indices) = match &*head_type {
            Subterm::InductType(InductType {
                name,
                universes,
                params,
                indices,
            }) => (*name, universes.clone(), params.clone(), indices.clone()),
            _ => {
                let used = TypedUse::Arms { none: vacuous };
                if let Some(undetermined) = undetermined_type(context, &head, &head_type, used) {
                    return Err(undetermined);
                }
                let fields = match vacuous {
                    true => None,
                    false => fields_read_here(context, &head_type),
                };
                return Err(refused_scrutinee(
                    context,
                    [&head, &written, &head_type],
                    // What is refused here is no family, so no constructor of it holds anything, and a function may answer one.
                    |type_| matches!(type_, Subterm::InductType(_)),
                    move |written, reduced| {
                        Error::not_a_induct_type(written, reduced, vacuous, fields)
                    },
                ));
            }
        };

        // The indices as the certifier reads them, a variable an outer arm refined (`s` to `Scan/bad()`) spelled as its value and nothing reduced: what the certifier reads a case's goal off. Inversion reads each side by the judgment's reduction itself, so an index a guard in force answers is read as its case value there.
        let actual_indices = indices
            .iter()
            .map(|index| context.certifier_spelling(index))
            .collect::<Vec<_>>();

        let Some(family) = context.induct_decl(&name) else {
            return Err(Error::unknown_declaration(name));
        };
        let rep_public = family.rep_public();
        // The family's constraints instantiated where the scrutinee stands, once: every later read of the family is of the constructors the arms name, at these universes.
        context
            .induct_facet(&name, &universes, |_| Ok(()))
            .expect("a family the registry holds is read at an occurrence's universes")?;

        // Opacity covers every eliminator, including defaults and vacuous or inversion-discharged matches. Check before coverage or index refinement can reveal representation facts.
        if context.closed_representation(&name, rep_public) {
            return Err(Error::private_representation(name));
        }

        let goal = resolve_goal(context, goal, mode)?;

        let proposition = is_prop(context, &head_type)?;
        let pinned = proposition && singleton_eliminable(context, &name, &universes, &params)?;

        let mut split = Self {
            head,
            stands,
            head_type,
            name,
            universes,
            params,
            actual_indices,
            goal,
            proposition,
            pinned,
            known: None,
            convoy: None,
            kept,
            told,
        };
        if !split.proposition {
            split.known = read_case(
                context,
                [&split.head, &split.stands, &split.head_type],
                |context, value| split.apart(context, value),
            )?;
        }

        Ok(split)
    }

    /// Learn the constructor the scrutinee computes to where its match stands ([`computed_case`]), where none was read of it as the match was resolved: asked once of a match, when it is known whether one of the family's is left to no arm, `uncovered`. Nothing is learned of a proposition, whose constructors no program tells apart.
    pub fn learn(&mut self, context: &mut Context, uncovered: bool) -> Result<(), Error> {
        if !self.proposition && self.known.is_none() {
            self.known = computed_case(
                context,
                [&self.head, &self.stands, &self.head_type],
                uncovered,
                |context, value| self.apart(context, value),
            )?;
        }

        Ok(())
    }

    /// The case `value` is at as it stands, of the family matched on ([`constructor_apart`]).
    fn apart(&self, context: &Context, value: &Term) -> Option<(Atom, Vec<Term>)> {
        constructor_apart(context, &self.name, value)
    }

    /// The constructor the scrutinee is known to be a value of.
    pub fn known_tag(&self) -> Option<&Atom> {
        self.known.as_ref().map(|known| &known.case)
    }

    /// Whether the match is on an equation whose two sides are one where it stands, so that its case, `refl()`, states nothing: the `unused-case` lint's question, asked on [`LINT_ALLOWANCE`] with nothing committed. Two sides a term still open stands between, and two the allowance does not reach the end of, are not told to be one.
    pub fn equates_a_term_with_itself(&self, context: &mut Context) -> bool {
        let equality = Global::Authored(context.syntax().equality.family.authored());
        let [left, right] = self.actual_indices.as_slice() else {
            return false;
        };

        self.name == equality
            && context.aside(LINT_ALLOWANCE, |context| {
                one_once_joined(context, left, right, false) == Ok(true)
            })
    }

    /// This match written as the body of a function of its equation's right side, where its goal names one its case leaves standing ([`Convoy::of`]), so that its arm reads that side as the left. Where it is left as it was, what looking for the side solved or joined is undone.
    pub fn written_as_a_function(self, context: &mut Context) -> Result<Self, Error> {
        self.written_as_a_function_of(context, Moved::Term)
    }

    /// This match, its equation left standing where its case would solve a variable that leads back to itself ([`Convoy::left_standing`]).
    pub fn leaving_a_circle(mut self, context: &mut Context) -> Result<Self, Error> {
        if self.convoy.is_none() {
            self.convoy = Convoy::left_standing(context, &self)?;
        }

        Ok(self)
    }

    fn written_as_a_function_of(
        mut self,
        context: &mut Context,
        moved: Moved,
    ) -> Result<Self, Error> {
        let convoy =
            context.kept_where(|context| Convoy::of(context, &self, moved), Option::is_some);
        self.convoy = convoy?;

        Ok(self)
    }

    /// The indices the scrutinee's type is written with, a name for a value matched around among them, which [`NominalSplit::actual_indices`] reads as its value.
    fn written_indices(&self) -> &[Term] {
        let Subterm::InductType(InductType { indices, .. }) = &*self.head_type else {
            unreachable!("a resolved scrutinee is a value of its family");
        };

        indices
    }

    /// The match on this one's equation turned round, `Eq/sym(e)` for `e`.
    fn turned_round(
        &self,
        context: &mut Context,
        goal: &Lowered,
        mode: &Mode,
        vacuous: bool,
    ) -> Result<Self, Error> {
        let sym = context.syntax().equality.sym;
        let turned = Lowered::apply(
            Lowered::written(Global::Authored(sym.authored())),
            [embed(&self.head)],
        );
        let scrutinee = Scrutinee::read(context, &turned)?;

        NominalSplit::resolve(context, scrutinee, goal, mode, vacuous)
    }

    /// The match made of its equation turned round where its left side names a value matched around and its right does not, `Eq/sym(r)` for `r : Eq()(g(xs, v), 0)` in an arm on `v`, and this match where it is not so.
    ///
    /// The case solves its payload to the left side, and the certifier reads that with every local's value put for it. A value matched around is its case there, at another type than it was declared at where an index equation is left standing, so `g(xs, v)` is no term. The other way round the payload is the side that names no such value, and the two sides are left standing.
    pub fn on_its_typed_side(
        self,
        context: &mut Context,
        goal: &Lowered,
        mode: &Mode,
        vacuous: bool,
    ) -> Result<Self, Error> {
        let equality = context.syntax().equality;
        if self.name != Global::Authored(equality.family.authored())
            || !in_scope(context, &[equality.sym])
        {
            return Ok(self);
        }
        let [left, right] = self.written_indices() else {
            unreachable!("an equation has two sides");
        };

        match !self.is_a_side_by_value(context, left)? && self.is_a_side_by_value(context, right)? {
            true => self.turned_round(context, goal, mode, vacuous),
            false => Ok(self),
        }
    }

    /// Whether `side`, of this match's equation, is a term of its type as the certifier reads it: it is unless an arm around holds a value to a case at another type ([`Context::holds_a_case_apart`]) and the side comes to that case, or names a value it is put for.
    fn is_a_side_by_value(&self, context: &mut Context, side: &Term) -> Result<bool, Error> {
        if !context.holds_a_case_apart() {
            return Ok(true);
        }
        let [carrier] = self.params.as_slice() else {
            unreachable!("an equation is of one type");
        };
        let spelled = context.certifier_spelling(side);
        let read = known_as(context, &spelled);
        let typed = context.asking(|context| check(context, &embed(&read), carrier.clone()));

        Ok(typed.probed()?.is_some())
    }

    /// The match made of its equation turned round, `Eq/sym(e)` for `e : Eq()(f(n), n)`, where that is written as a function and this one is not ([`NominalSplit::written_as_a_function`]), and this match where it is not so.
    ///
    /// The arm reads the right side as the left, which inversion does by solving a variable there, and cannot where the left holds it: `n` is not to be `f(n)`. The other way round the arm reads `f(n)` as `n`, which ends. So a match on an equation has the form the elaborator reads any equation in, what is replaced against what replaces it, wherever the way it is written would teach its arm nothing.
    ///
    /// The function is written only where the goal names what it replaces, so a match whose goal names `n` alone stays as it is.
    pub fn on_its_form(
        self,
        context: &mut Context,
        goal: &Lowered,
        mode: &Mode,
        vacuous: bool,
    ) -> Result<Self, Error> {
        let equality = context.syntax().equality;
        if self.convoy.is_some()
            || self.name != Global::Authored(equality.family.authored())
            || !in_scope(context, &[equality.sym])
        {
            return Ok(self);
        }
        let [left, right] = self.actual_indices.as_slice() else {
            unreachable!("an equation has two sides");
        };
        let leads_back = match &**right {
            Subterm::Var(var) => var
                .as_free()
                .is_some_and(|name| left != right && left.mentions_free(name)),
            _ => false,
        };
        if !leads_back {
            return Ok(self);
        }

        let turned = context.kept_where(
            |context| {
                self.turned_round(context, goal, mode, vacuous)?
                    .written_as_a_function(context)
            },
            |turned| turned.convoy.is_some(),
        )?;

        Ok(match turned.convoy {
            None => self,
            Some(_) => turned,
        })
    }

    /// This match on an equation written as the body of a function of its right side where that is a variable its left side holds, which no case solves and the goal names, so that its arm reads the variable as the left side. The last form a match on an equation is asked for: turned round, the arm reads the left side as the variable, which ends ([`NominalSplit::on_its_form`]).
    pub fn moving_its_variable(self, context: &mut Context) -> Result<Self, Error> {
        match self.convoy.is_some() {
            true => Ok(self),
            false => self.written_as_a_function_of(context, Moved::Variable),
        }
    }

    /// The match's own type: the result at the scrutinee's actual indices and the scrutinee itself.
    pub fn result_type(&self) -> Term {
        self.goal.clone()
    }

    /// The large-elimination guard, asked before an arm is read: a strict proposition may not be eliminated into a relevant (data) result — observing which inhabitant it was would break proof irrelevance. Permitted only by *empty* elimination (no arm, every constructor ruled out) or by the elimination of a family with one constructor whose every payload its indices pin. `armless` says the match writes no arm and `defaulted` that it writes a catch-all.
    ///
    /// Answers whether the result's sort is still undecided, which [`NominalSplit::rebuild`] holds to `Prop` once the arms have decided it.
    pub fn admit(
        &self,
        context: &mut Context,
        armless: bool,
        defaulted: bool,
    ) -> Result<bool, Error> {
        // A match with no arm is vacuous: the coverage check below proves every constructor ruled out at the scrutinee's indices, so nothing is eliminated. Any other is judged by the family's declared constructors, as the certifier judges it, so a second constructor the indices rule out here counts all the same. A catch-all default stands in for more than one constructor — a relevant result branching on an erased scrutinee's tag is exactly what this guard forbids — so it is never permitted here. (A prop-into-prop defaulted match never reaches this branch.)
        let permitted = !defaulted && (armless || self.pinned);
        // Every other match on a proposition answers a proposition and nothing else. A result known for data is refused here, before an arm is read. One whose sort nothing has decided waits for the arms, which decide it where they are typed, and is held to `Prop` after them ([`hold_prop`]): so a match its arms make data is refused as this elimination, and not as a mismatch in an arm.
        Ok(match self.proposition && !permitted {
            false => false,
            true => {
                // A result no sort is read of is one nothing has decided: it waits for the arms as an unsolved one does, and is held to `Prop` after them.
                let Some(quality) = quality_of(context, &self.goal)? else {
                    return Ok(true);
                };
                SortReader::ElaborateInductMatch.answering(context, quality);
                match quality {
                    Quality::Prop => false,
                    Quality::Meta(_) => true,
                    Quality::Type | Quality::Param(_) => {
                        return self.eliminated_into_data(context, defaulted);
                    }
                }
            }
        })
    }

    /// The refusal of this match, on a proposition, into its result, which is no proposition: this elimination's. Where the result stands at a `Sort` the declaration wrote, it is a type's because an earlier term decided so, the reader having written neither sort, and the refusal is that the two terms decide it apart. `defaulted` says that the match writes a catch-all, which takes nothing out.
    fn eliminated_into_data<T>(&self, context: &mut Context, defaulted: bool) -> Result<T, Error> {
        if let Some(other) = decided_sort_of(context, &self.goal) {
            return Err(Error::sort_decided_twice(true, other));
        }
        let holds_proofs = !defaulted && self.holds_proofs_alone(context)?;

        Err(Error::large_elim_of_prop(self.name, holds_proofs))
    }

    /// Whether the family declares one constructor, which holds proofs and nothing else: a match that answers one of them takes it out, where no match takes them into data.
    fn holds_proofs_alone(&self, context: &mut Context) -> Result<bool, Error> {
        let Some(payload) = sole_payload(context, &self.name, &self.universes, &self.params)?
        else {
            return Ok(false);
        };

        context.with_frame(|context| {
            let (held, _) = open_payload(context, payload);
            for payload in &held {
                let type_ = context
                    .assumption(payload)
                    .cloned()
                    .expect("a payload is assumed as it is opened");
                if !is_prop(context, &type_)? {
                    return Ok(false);
                }
            }

            Ok(!held.is_empty())
        })
    }

    /// Every written arm must name a constructor: the refusal of the first of `tags` that names none. Coverage is decided per constructor — a missing arm is legal iff inversion proves it impossible ([`NominalSplit::ruled_out`]).
    pub fn declared<'t>(
        &self,
        context: &Context,
        tags: impl IntoIterator<Item = &'t Atom>,
    ) -> Result<(), Error> {
        let family = self.family(context);
        let Some(tag) = tags.into_iter().find(|tag| !family.declares(tag)) else {
            return Ok(());
        };

        // Each constructor as a pattern writes it, so the report shows what the arm could have named.
        let constructors = family
            .constructor_order()
            .map(|constructor| spelled(family, constructor))
            .collect();

        Err(Error::unknown_match_constructor(
            self.name,
            tag.to_string(),
            constructors,
        ))
    }

    /// The constructor of the scrutinee's family `name` spells, as a pattern writes it: what a binder of that name standing for the arms' default was likely meant as.
    pub fn constructor_named(&self, context: &Context, name: &str) -> Option<String> {
        let family = self.family(context);
        family
            .constructor_order()
            .find(|constructor| constructor.as_string() == name)
            .map(|constructor| spelled(family, constructor))
    }

    /// The scrutinee's family as the registry holds it, read by reference: what is instantiated of it is read where it is needed, at the scrutinee's universes, whose constraints [`NominalSplit::resolve`] instantiated.
    fn family<'c>(&self, context: &'c Context) -> &'c InductDecl {
        context
            .induct_decl(&self.name)
            .expect("a resolved scrutinee's family is registered")
    }

    /// The family's index telescope at the scrutinee's parameters and universes: what a case's index equations are read at ([`solve_case_indices`]).
    fn indices(&self, context: &Context) -> Result<Telescope<()>, Error> {
        self.family(context)
            .at(&self.universes)
            .indices_at(&self.params)
            .map_err(Error::from)
    }

    /// The constructors a match's arms are elaborated at, in the order the family declares them, which is the order its arms are stored in however they are written: two matches differing only in how their arms were written produce the same term. Where a catch-all stands, the ones `written` names, each once, the default taking the rest, so nothing else is read of the family; otherwise every one, each a written arm or a missing one to rule out. A tag the family does not declare is none of them ([`NominalSplit::declared`] refuses it).
    pub fn cases<'t>(
        &self,
        context: &Context,
        written: impl IntoIterator<Item = &'t Atom>,
        defaulted: bool,
    ) -> Vec<Atom> {
        let family = self.family(context);
        match defaulted {
            true => {
                let mut named = written
                    .into_iter()
                    .filter_map(|tag| Some((family.constructor_index(tag)?, tag)))
                    .collect::<Vec<_>>();
                named.sort_unstable_by_key(|&(position, _)| position);
                named.dedup_by_key(|&mut (position, _)| position);
                named.into_iter().map(|(_, tag)| tag.clone()).collect()
            }
            false => family.constructor_order().cloned().collect(),
        }
    }

    /// Whether a constructor no arm names is left possible, past the ones the arms `named`: what a row that writes a binder is the arm of. An unindexed family leaves one where it declares more than the arms name, which is read off the names alone; an indexed one where inversion rules out not every one of the rest.
    pub fn leaves_unnamed<'t>(
        &self,
        context: &mut Context,
        named: impl IntoIterator<Item = &'t Atom>,
    ) -> Result<bool, Error> {
        let family = self.family(context);
        let named = named
            .into_iter()
            .filter(|tag| family.declares(tag))
            .collect::<HashSet<_>>();
        if !self.indexed() {
            return Ok(named.len() < family.constructors().len());
        }
        let unnamed = family
            .constructor_order()
            .filter(|tag| !named.contains(tag))
            .cloned()
            .collect::<Vec<_>>();
        for tag in &unnamed {
            if !self.ruled_out(context, tag)? {
                return Ok(true);
            }
        }

        Ok(false)
    }

    /// The one constructor the arms `named` leave of a family with no index, where they leave one: the case a row that writes a binder is the arm of. `None` over a family with indices, whose arm types the scrutinee at its case's targets: where the unifier leaves an equation of the indices standing, an arm that names no constructor would lose the type the scrutinee was declared at.
    pub fn one_unnamed<'t>(
        &self,
        context: &Context,
        named: impl IntoIterator<Item = &'t Atom>,
    ) -> Option<Atom> {
        if self.indexed() {
            return None;
        }
        let named = named.into_iter().collect::<HashSet<_>>();
        let mut left = self
            .family(context)
            .constructor_order()
            .filter(|tag| !named.contains(tag));

        match (left.next(), left.next()) {
            (Some(tag), None) => Some(tag.clone()),
            _ => None,
        }
    }

    /// Whether the arm for `tag` may be left out.
    ///
    /// Inversion — checker-verified omission: a missing arm is accepted iff first-order unification of the scrutinee's actual indices against this case's targets finds a *definite* clash — the answer a written arm is checked under, so an arm may be left out exactly where the certifier would type none of it. The arm is then pruned (erase fills its slot with an unreachable body); anything short of definite keeps the arm mandatory.
    pub fn ruled_out(&self, context: &mut Context, tag: &Atom) -> Result<bool, Error> {
        // An unindexed inductive has nothing to invert: every arm is reachable and a missing one is plainly missing.
        if self.actual_indices.is_empty() {
            return Ok(false);
        }

        let payload = self.payload(context, tag)?;
        let indices = self.indices(context)?;

        // The case is opened as a written arm's is, its binders assumed, so inversion solves it as it solves the arm: a binder's solution must fit its variable, which is read at the binder's type.
        let inversion = context.with_frame(|context| {
            let (labels, ix_c) = open_payload(context, payload);
            solve_case_indices(context, &indices, &self.actual_indices, &ix_c, &labels)
        })?;

        Ok(matches!(inversion, Invert::Impossible))
    }

    /// The scrutinee's indices, each reduced where the match stands.
    pub fn actual_indices(&self) -> &[Term] {
        &self.actual_indices
    }

    /// Whether the family is indexed, which is where inversion may excuse an arm left out.
    pub fn indexed(&self) -> bool {
        !self.actual_indices.is_empty()
    }

    /// The refusal of a match that leaves out the arm for `tag` where nothing rules the case out.
    pub fn missing(&self, tag: &Atom) -> Error {
        match self.actual_indices.is_empty() {
            true => Error::match_case_missing(self.name, tag.to_string()),
            false => Error::missing_arm_not_impossible(tag.clone()),
        }
    }

    /// The family the scrutinee is of.
    pub fn family_name(&self) -> Global {
        self.name
    }

    /// The constructor `tag` names, declared beside the family it constructs: what a pattern written with the tag names.
    pub fn constructor(&self, tag: &Atom) -> Option<Global> {
        self.name.member(tag.as_str())
    }

    /// The payload of `tag`'s case, at the scrutinee's parameters and universes: that one constructor of the family instantiated.
    pub fn payload(&self, context: &Context, tag: &Atom) -> Result<Telescope<Vec<Term>>, Error> {
        self.family(context)
            .at(&self.universes)
            .payload(tag, &self.params)
            .expect("constructor instantiates at its inductive's parameters")
            .map_err(Error::from)
    }

    /// The value of `tag`'s case over `labels`, its payload's binders: what the arm's refinement puts for the other occurrences of the scrutinee in its body.
    fn case_value(&self, tag: &Atom, labels: &[Free]) -> Term {
        // Built at the scrutinee's own universe levels, because this value outlives the refinement: the goal is read at it, so it is what a metavariable in an arm's expected type is solved to — the `@z` of an `Eq/refl()` against `Eq()(len(xs), len(xs))` — and a level-less occurrence of a polymorphic family zonks into the definition, where the arity check (or, for a prelude family it cannot see, the certifier) refuses it.
        Term::variant_at(
            self.name,
            self.universes.clone(),
            self.params.clone(),
            tag.clone(),
            labels.iter().map(Term::free_var).collect::<Vec<_>>(),
        )
    }

    /// Whether the arm of `tag` is typed where the match stands ([`Known::elsewhere`]). The constructor alone tells it, whatever the value holds: over `some(f(j))`, written in the match or what a local stands for, the match stands, `f(j)` being no name, and its `none()` arm is one the certifier does not type, or withdraws its refusal of where the constructor is written as a call.
    fn stands_elsewhere(&self, context: &Context, tag: &Atom) -> bool {
        !self.proposition
            && (Known::elsewhere(&self.known, tag).is_some()
                || self
                    .apart(context, &matched_on(context, &self.head))
                    .is_some_and(|(read, _)| read != *tag))
    }

    /// What the scrutinee's indices leave standing in the arm at `value` comes to ([`Steps`]), read off the name above the match that keeps the type the scrutinee was declared at, or told by the function a proof is handed to. `closes` says that nobody wrote the arm.
    ///
    /// Nothing of an equation's own case, which is taken apart ahead of the match on it ([`Scrutinee::ahead`]).
    fn steps(&self, context: &mut Context, value: &Term, closes: bool) -> Result<Steps, Error> {
        if !self.told.is_empty() {
            return Steps::of(context, self.told.clone(), closes);
        }
        let Some(kept) = &self.kept else {
            return Ok(Steps::default());
        };
        if self.proposition || self.convoy.is_some() {
            return Ok(Steps::default());
        }
        let Subterm::Variant(case) = &**value else {
            unreachable!("a family's case is a constructed value");
        };
        let kept = match &self.known {
            None => kept.clone(),
            // The arm's names are the parts.
            Some(known) if known.case == case.tag => return Ok(Steps::default()),
            // An arm the known value rules out is in no program, and its author may read its indices as in any other: the name above the match stands for the value known, so its case has one here.
            Some(_) => {
                let itself = context.fresh(None);
                context.define_assuming(&itself, &self.head_type, value);

                Term::free_var(&itself)
            }
        };
        let family = InductType {
            name: self.name,
            universes: self.universes.clone(),
            params: self.params.clone(),
            indices: self.actual_indices.clone(),
        };
        let said = said_by(context, &family, case, &kept, &kept)?;

        Steps::of(context, said, closes)
    }

    /// The case of `tag`, whose `payload` is opened under `labels`, one for each of its binders, each assumed at its declared (dependent) type: `body` is handed the type the arm is typed at, in the frame it is typed in, and answers the arm, which is closed over every payload. `closes` says that nobody wrote the arm, so equations that rule it out are its body.
    pub fn arm(
        &self,
        context: &mut Context,
        tag: &Atom,
        payload: Telescope<Vec<Term>>,
        labels: &[Free],
        closes: bool,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<(Atom, InductArm), Error> {
        let arity = payload.len();
        let payload_plicities = payload.marks();
        let ctor_val = self.case_value(tag, labels);

        // A function's body is matched on its own parameter, at the equation's left side twice over: the side moved is read as the one kept ([`Convoy::enter`]).
        let (head, actual_indices) = match &self.convoy {
            None => (self.head.clone(), self.actual_indices.clone()),
            Some(convoy) => (convoy.head(), convoy.sides_in_the_arm()),
        };

        let elsewhere = self.stands_elsewhere(context, tag);
        let (body, held, put) = in_arm(context, &head, &ctor_val, |context, ruled_out| {
            let goal = match &self.convoy {
                None => self.goal.clone(),
                Some(convoy) => convoy.enter(context),
            };
            let [stated, over] = over_its_value(context, &goal, &head);
            let family = InductCase {
                name: &self.name,
                universes: &self.universes,
                params: &self.params,
                actual_indices: &actual_indices,
                kept: self.kept.as_ref(),
            };
            let assumed = match self.convoy {
                None if elsewhere => {
                    context.open_arm(&head, &ctor_val);
                    ScrutineeCase::Unbound
                }
                None => ScrutineeCase::Whole,
                Some(_) => ScrutineeCase::Unbound,
            };
            let EnteredCase {
                type_: case,
                read_as,
                solutions,
                written,
                clash,
            } = enter_induct_case(context, &head, family, &ctor_val, labels, payload, assumed)?;
            let Subterm::InductType(InductType {
                indices: targets, ..
            }) = &*case
            else {
                unreachable!("a family's case is typed at the family");
            };
            let targets = targets.clone();
            // An arm whose indices clash is unreachable: it is checked as is, with nothing solved, and an error it raises is reported as one in an arm that may be left out, or withdrawn with the arm where elaboration built the match ([`or_as_built`]).
            if clash {
                let scrutinee = Term::induct_type_at(
                    self.name,
                    self.universes.clone(),
                    self.params.clone(),
                    actual_indices.clone(),
                );
                *ruled_out = Some(context.rule_out_arm(case, scrutinee));
            }

            // Where an arm holds a value to a case at another type, what this case solves by a side that comes to that case is no term, and the match is refused here, as the certifier would refuse it. The solution is read as what an arm says it is and never computed to learn it: it may be a value no budget works out, or one that goes round by the match it stands in. Where its type is open yet, it is judged once that is known.
            if context.holds_a_case_apart() {
                for (name, solution) in &solutions {
                    let type_ = context
                        .assumption(name)
                        .expect("a case solves a local in scope")
                        .substitute(&solutions);
                    let spelled = context.certifier_spelling(solution);
                    let read = known_as(context, &spelled);
                    let fits = |context: &mut Context| check(context, &embed(&read), type_.clone());
                    let answered = match context.asking(fits) {
                        // Put again as the attempt's own, so that what waits is parked where the context stands, and refused there, if it is, once it is solved. Representation privacy is not asked again, as an oracle does not ask it.
                        Err(error) if error.is_undecided() => context.with_suppressed_privacy(fits),
                        answered => answered,
                    };
                    answered?;
                }
            }

            if let Some(Known { case, parts, .. }) = &self.known
                && case == tag
                && !parts.is_empty()
            {
                name_parts(context, (&head, &ctor_val), labels, parts);
            }

            // The goal at this case: for each index that is a variable the case solves, the side it was solved by, as the certifier binds it, and its value for the scrutinee. One it does not solve is no other term by it, and the equation that stands of it is moved along by itself ([`Steps::around`]). The goal as it stands where the scrutinee is a value of another.
            let named = solutions
                .iter()
                .zip(&written)
                .filter(|((name, _), _)| actual_indices.contains(&Term::free_var(name)))
                .map(|((name, _), side)| (*name, side.clone()))
                .collect::<Vec<_>>();
            let expected = match elsewhere {
                true => goal,
                false => goal_in_arm(&stated, &over, [&named, &solutions], (&read_as, &ctor_val)),
            };
            // What the equations hold each payload binder to, kept for the arm that is rebuilt below.
            let held = solutions
                .iter()
                .filter(|(name, solution)| labels.contains(name) && computes_nothing(solution))
                .cloned()
                .collect::<Vec<_>>();
            let put = solutions
                .into_iter()
                .filter(|(name, _)| self.told.iter().any(|equated| equated.puts(name)))
                .collect::<Vec<_>>();
            // Read off the indices the scrutinee was declared at, whichever stand for them in a function it is handed to.
            let put_for = self
                .told
                .iter()
                .flat_map(Equated::put_for)
                .collect::<Vec<_>>();
            let indices = actual_indices
                .iter()
                .map(|index| index.substitute(&put_for))
                .collect::<Vec<_>>();
            let steps = self
                .steps(context, &ctor_val, closes)?
                .following(followed(context, &indices, &targets));
            let body = steps.where_read(context, expected, Box::new(body))?;

            Ok((body, held, put))
        })?;
        // The variables put for a value's indices are named in no arm, each being the case's index there, so that they stand in types alone and erasure leaves uncomputed what they are put for.
        let body = as_solved(&body, &put);

        // A match on a proposition whose one constructor is wholly pinned writes a payload binder as what the arm's equations hold it to, which is the index that pins it wherever the scrutinee's indices unify with the constructor's. An arm written so names no payload, and on a closed term the match is its body with the proof unreduced. A binder the equations leave open stays named: the arm is typed at it, and reduction binds it to the index when the match fires. So does one held to a term that computes: written at each place the arm names it, what an author wrote once would be computed at each, and erasure binds the name to the index once.
        let body = match self.pinned {
            true => body.substitute(&held),
            false => body,
        };

        let label_refs = labels.iter().collect::<Vec<_>>();
        // Rebuild the arm over every payload under the constructor's canonical marks, so a re-elaborated arm writes each binder and re-checks identically (idempotence). Whether a payload is a proof is its constructor's to say, which the closed machine asks of its host where the arm fires.
        Ok((
            tag.clone(),
            InductArm::new(
                Scope::close(Many(arity), &label_refs, body),
                payload_plicities,
            ),
        ))
    }

    /// The catch-all: `body` is handed the type it is typed at and answers it. It binds nothing and refines no index, so it is typed at the unrefined head — the result at the actual scrutinee, exactly as [`SwitchSplit::default`] types its default.
    pub fn default(
        &self,
        context: &mut Context,
        named: Rc<[Atom]>,
        body: impl FnOnce(&mut Context, Term) -> Result<Term, Error>,
    ) -> Result<Term, Error> {
        context.with_frame(|context| {
            context.pass_over(self.head.clone(), named);

            body(context, self.goal.clone())
        })
    }

    /// The match over `cases`, in the order [`NominalSplit::cases`] gives, and the catch-all where one is written. `undecided` is what [`NominalSplit::admit`] answered, and `term` the match a sort decided here is reported with.
    pub fn rebuild(
        &self,
        context: &mut Context,
        cases: Vec<(Atom, InductArm)>,
        default: Option<Term>,
        undecided: bool,
        term: &Lowered,
    ) -> Result<(Term, Term), Error> {
        if undecided && !hold_prop(context, &self.goal, term.extent())? {
            return self.eliminated_into_data(context, default.is_some());
        }

        // A known scrutinee takes its arm whatever the others say, so the match is that arm at the parts it holds, or the catch-all where no arm is its case's.
        if let Some(known) = &self.known {
            let taken = match cases.iter().find(|(tag, _)| *tag == known.case) {
                Some((_, arm)) if let Some(own) = known.apart() => {
                    let rebuilt = self.written_apart(context, own, (&known.case, arm))?;

                    return Ok((rebuilt, self.goal.clone()));
                }
                Some((_, arm)) => Some(arm.open(&known.parts.iter().collect::<Vec<_>>())),
                None => default.clone(),
            };
            if let Some(taken) = taken {
                return Ok((known.rebuilt(taken), self.goal.clone()));
            }
        }

        // A match with one arm over a proposition whose indices pin its payload states the instance it eliminates: reduction fires it on that instance and reads no binder's type, so what it is moves with the term and with nothing else.
        let (head, head_type, goal) = match &self.convoy {
            None => (self.stands.clone(), &self.head_type, &self.goal),
            Some(convoy) => (convoy.head(), convoy.head_type(), convoy.goal()),
        };
        let stated =
            (self.pinned && default.is_none() && cases.len() == 1).then(|| head_type.clone());
        let matched = Subterm::Match(Match {
            head,
            goal: goal.clone(),
            cases: Cases::Induct {
                family: self.name,
                cases,
                default,
                stated,
            },
        })
        .into();
        let rebuilt = match &self.convoy {
            None => matched,
            Some(convoy) => convoy.applied(matched),
        };

        Ok((rebuilt, self.goal.clone()))
    }

    /// The match as `own` is applied to it: `taken`, the arm of the case the scrutinee is at, under the names it was written with, and every other the family declares ruled out, but for one the indices leave out.
    fn written_apart(
        &self,
        context: &mut Context,
        own: &OwnNames,
        (taken, arm): (&Atom, &InductArm),
    ) -> Result<Term, Error> {
        let mut cases = Vec::new();
        for tag in self.cases(context, [], false) {
            let payload = self.payload(context, &tag)?;
            let marks = payload.marks();
            let (labels, body) = if tag == *taken {
                let labels = arm
                    .hint_iter()
                    .map(|hint| context.fresh(hint))
                    .collect::<Vec<_>>();
                let binders = labels.iter().map(Term::free_var).collect::<Vec<_>>();
                let body = arm.open(&binders.iter().collect::<Vec<_>>());

                let mut cursor = payload.cursor();
                let mut typed = Vec::new();
                for label in &labels {
                    let Entry { domain, .. } = cursor
                        .entry()
                        .expect("a case's binders parallel its telescope");
                    typed.push((*label, domain));
                    cursor.advance(Term::free_var(label));
                }
                let value = self.case_value(&tag, &labels);
                let body = own.taken(context, (&typed, &value), &self.goal, body)?;

                (labels, body)
            } else if self.ruled_out(context, &tag)? {
                continue;
            } else {
                let labels = marks.iter().map(|_| context.fresh(None)).collect();

                (labels, own.ruled_out(&self.goal))
            };
            let body = Scope::close(Many(labels.len()), &labels.iter().collect::<Vec<_>>(), body);
            cases.push((tag, InductArm::new(body, marks)));
        }

        Ok(own.applied(
            Subterm::Match(Match {
                head: own.head(),
                goal: self.goal.clone(),
                cases: Cases::Induct {
                    family: self.name,
                    cases,
                    default: None,
                    stated: None,
                },
            })
            .into(),
        ))
    }
}

/// `matched`, or `own` applied to it where the match is written apart.
fn applied(own: Option<&OwnNames>, matched: Term) -> Term {
    match own {
        None => matched,
        Some(own) => own.applied(matched),
    }
}

/// For each payload of `tag`'s case, the binder among `written` that names it, or `None` where none does.
///
/// An arm's written binders meet the payload's slots as a lambda's meet a function type's ([`align()`]): the plain binders are the plain payloads, in order, and between two of them the hidden binders written are the first of their run. A hidden payload no binder was written for is bound all the same, hintless, so nothing in the arm names it and it is in scope as its mark makes it.
pub fn payload_fills(
    tag: &Atom,
    payload: &Telescope<Vec<Term>>,
    written: &[Plicity],
) -> Result<Vec<Option<usize>>, Error> {
    let payload_plicities = payload.marks();
    let plain = |marks: &[Plicity]| {
        marks
            .iter()
            .filter(|mark| **mark == Plicity::Explicit)
            .count()
    };
    align(&payload_plicities, written)
        .map_err(|misaligned| match misaligned {
            // Plain payloads against plain binders: a hidden payload is bound rather than written, so a total would name a count the arm may not write.
            Misaligned::Missing | Misaligned::Extra { .. } => {
                Error::ctor_arity_mismatch(tag.clone(), plain(&payload_plicities), plain(written))
            }
            Misaligned::Mark { member, slot } => Error::hidden_member_out_of_order(
                written[member],
                payload_plicities[slot],
                payload.hints()[slot],
            ),
            // A marked binder with no hidden payload left in its run: at the plain payload the plain binders before it have reached, which no mark binds, or past the last.
            Misaligned::Surplus { member } => {
                match stands_at(&payload_plicities, written, member) {
                    Some(slot) => Error::BinderPlicityMismatch {
                        site: BinderSite::Payload {
                            constructor: tag.to_string(),
                        },
                        position: slot + 1,
                        binder: None,
                        expected: payload_plicities[slot],
                        written: written[member],
                    },
                    None => Error::hidden_member_without_slot(written[member]),
                }
            }
        })
        .map(|fills| fills.into_iter().map(Fill::member).collect())
}

/// A nominal match written one level deep, beneath what is written ahead of it ([`WrittenAhead`]).
///
/// One the prover makes is written as it is, and stands nowhere in a program: its proof is finished as it is made, and taken apart again it grows without end.
fn elaborate_induct_match(
    context: &mut Context,
    input: InductMatchInput<'_>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    if input.term.extent().is_none() {
        return elaborate_arms(context, input, mode);
    }
    let vacuous = input.cases.is_empty() && input.default.is_none();
    let (scrutinee, above) = input.scrutinee.kept_above(context);

    above.around(context, |context| {
        let expected = mode.expected();
        let Some(ahead) = scrutinee.ahead(context, vacuous, expected.as_ref())? else {
            return elaborate_arms(context, InductMatchInput { scrutinee, ..input }, mode);
        };
        let goal = resolve_goal(context, input.goal, &mode)?;
        let matched = ahead.around(
            context,
            scrutinee,
            goal.clone(),
            Box::new(|context, scrutinee, expected| {
                let mode = Mode::Check(mode.at(expected));

                elaborate_arms(context, InductMatchInput { scrutinee, ..input }, mode)
                    .map(|(matched, _)| matched)
            }),
        )?;

        Ok((matched, goal))
    })
}

/// The arms of a nominal match written one level deep, each its lowered body under the binders it writes, checked.
fn elaborate_arms(
    context: &mut Context,
    input: InductMatchInput<'_>,
    mode: Mode,
) -> Result<(Term, Term), Error> {
    let InductMatchInput {
        scrutinee,
        goal,
        cases,
        default,
        term,
    } = input;

    // A match with no arms is a vacuous elimination — either of an inductive that declares no case or of one whose every constructor inversion-clashes at the scrutinee's indices. Such a match compiles to unreachable code that never inspects the scrutinee. A proof/type scrutinee carries no runtime content (sort-driven erasure), so an empty match discharging an erased witness of falsity into a relevant result is sound without a usage discipline.
    let vacuous = cases.is_empty() && default.is_none();
    let mut split = NominalSplit::resolve(context, scrutinee, goal, &mode, vacuous)?;
    split.learn(context, false)?;
    let undecided = split.admit(context, cases.is_empty(), default.is_some())?;
    split.declared(context, cases.iter().map(|(tag, _)| tag))?;

    // Each written arm by its tag, the first written of a tag standing for it.
    let written = cases
        .iter()
        .rev()
        .map(|(tag, scope)| (tag, scope))
        .collect::<HashMap<_, _>>();
    // Built in the *declaration* order, not the written order, so the elaborated arm sequence is canonical. A catch-all default covers every un-enumerated constructor, so with one only the written arms are walked, and a missing arm needs neither the unindexed-completeness check nor index inversion — the default is checked once, below.
    let mut cases_elaborated = Vec::new();
    for tag in split.cases(context, cases.iter().map(|(tag, _)| tag), default.is_some()) {
        let tag = &tag;
        let Some(&scope) = written.get(tag) else {
            if split.ruled_out(context, tag)? {
                continue;
            }

            return Err(split.missing(tag));
        };

        let payload = split.payload(context, tag)?;
        let fills = payload_fills(tag, &payload, scope.plicities())?;

        // Open the telescope with fresh names, one per payload: a written binder's under its own label, each binder assumed at its declared (dependent) type.
        let labels = fills
            .iter()
            .map(|fill| match fill {
                Some(member) => context.fresh_from(scope.body().label(*member)),
                None => context.fresh(None),
            })
            .collect::<Vec<_>>();

        // The body is closed over the binders the arm wrote, which the alignment matched to their payloads in order.
        let written = labels
            .iter()
            .zip(&fills)
            .filter(|(_, fill)| fill.is_some())
            .map(|(label, _)| Lowered::free_var(label))
            .collect::<Vec<_>>();
        let written = written.iter().collect::<Vec<_>>();
        let body = scope.open(&written);
        let marks = payload.marks();
        let value = split.case_value(tag, &labels);
        cases_elaborated.push(or_as_built(
            context,
            [goal, &body],
            &split.goal,
            |context| {
                split.arm(
                    context,
                    tag,
                    payload,
                    &labels,
                    false,
                    |context, expected| check_as(context, &body, mode.at(expected)),
                )
            },
            |context| {
                Ok(split.ruled_out(context, tag)? || guarded_out(context, &split.head, &value)?)
            },
            |arm| {
                let labels = labels.iter().collect::<Vec<_>>();
                (
                    tag.clone(),
                    InductArm::new(Scope::close(Many(labels.len()), &labels, arm), marks),
                )
            },
        )?);
    }

    let default = default
        .map(|default| {
            let named = cases.iter().map(|(tag, _)| tag.clone()).collect();
            split.default(context, named, |context, expected| {
                check_as(context, default, mode.at(expected))
            })
        })
        .transpose()?;

    split.rebuild(context, cases_elaborated, default, undecided, term)
}

/// The zero-arm match on `proof`, a proof already elaborated at `empty`, a proposition nothing proves where the match stands, read at `mode`: what a leaf of a match no arm reaches is closed with where the facts in scope refute it. `term` is that match, which a report of the elimination names.
pub fn absurd(
    context: &mut Context,
    proof: Term,
    empty: Term,
    mode: Mode,
    term: &Lowered,
) -> Result<(Term, Term), Error> {
    let goal = Lowered::hole(context.mint_metavar());

    elaborate_induct_match(
        context,
        InductMatchInput {
            scrutinee: Scrutinee {
                stands: proof.clone(),
                subject: proof.clone(),
                term: proof,
                written: empty.clone(),
                type_: empty,
                uncovered: false,
                kept: None,
                told: Vec::new(),
            },
            goal: &goal,
            cases: &[],
            default: None,
            term,
        },
        mode,
    )
}

/// Open a case's instantiated telescope under a binder of the compiler's for each entry, named as the walk reaches it and entered as [`enter_induct_case`] enters a written arm's: the binders, and the index targets the signature terminates in, stated over them. The caller holds the frame the assumptions live in.
///
/// A written arm, an omitted one and a suggested constructor open their case the same way, so inversion is put the same question about each — which is also the question the certifier puts, its callers reaching the unifier through a payload open that assumes every binder.
pub fn open_payload(
    context: &mut Context,
    telescope: Telescope<Vec<Term>>,
) -> (Vec<Free>, Vec<Term>) {
    let mut cursor = telescope.cursor();
    let mut labels = Vec::new();
    while let Some(Entry { mark, domain, .. }) = cursor.entry() {
        let label = context.fresh(None);
        context.enter(&label, &domain, mark);
        cursor.advance(Term::free_var(&label));
        labels.push(label);
    }
    let targets = cursor.body().expect("a cursor past every entry");

    (labels, targets)
}

/// `constructor` of `family` as a pattern writes it: one placeholder per plain payload, a hidden one left out.
fn spelled(family: &InductDecl, constructor: &Atom) -> String {
    let payload = family
        .payload_plicities(constructor)
        .expect("a constructor spelled is its family's")
        .iter()
        .filter(|plicity| **plicity == Plicity::Explicit)
        .map(|_| "_")
        .collect::<Vec<_>>()
        .join(", ");
    format!("{constructor}({payload})")
}

/// Whether `term` may stand at each place a name stood, computing no more there than reading the name would: a variable, a literal, a sort or a type at its former, which nothing that runs reads, and one of these a literal was added to, taken from or divided into, a step of arithmetic a place.
///
/// The arithmetic is what the size order reads a descent off, and a name an equation holds is graded as it is written (`curios-cert`'s `Scope::graded`), so a recursion on the name descends where one on what it stands for does. A successor of what computes is not one: `slow(n) + 1` is a natural's node, and written at each place it runs `slow` at each.
fn computes_nothing(term: &Term) -> bool {
    let mut term = term;
    loop {
        if term.is_type_former() {
            return true;
        }
        term = match &**term {
            Subterm::Var(_)
            | Subterm::Sort(_)
            | Subterm::Intrinsic(
                Intrinsic::Nat(Nat::Zero)
                | Intrinsic::Int(_)
                | Intrinsic::Bool(_)
                | Intrinsic::Byte(_),
            ) => return true,
            Subterm::Intrinsic(Intrinsic::Nat(Nat::Succ(_, inner))) => inner,
            Subterm::Intrinsic(
                Intrinsic::NatSub(left, right)
                | Intrinsic::NatDiv {
                    dividend: left,
                    divisor: right,
                    ..
                },
            ) if right.as_nat().is_some_and(|nat| nat.to_natural().is_some()) => left,
            _ => return false,
        };
    }
}
