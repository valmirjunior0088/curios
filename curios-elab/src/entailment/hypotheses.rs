//! A bound asked again with the facts of the arms around it as hypotheses, where the search that reads them as the arms do has refused it.
//!
//! An arm's fact is an equation reduction applies: one answer at a time, at one height, in one order, so what the search reads of a guard depends on which matches stand around it and in which order. Asked here, no fact is in force and each is a hypothesis, and what is proved is the function of them, applied where the bound stands:
//!
//! ```text
//! ((xs: List(Nat), w: Nat, g: Holds(length(xs) < 10), e: Eq()(length(xs), w + 1)) -> Holds(w <= 8) => proof)(xs, w, Eq/refl(), Eq/refl())
//! ```
//!
//! Nothing rewrites inside it, so the two checkers read it alike and the order of the matches says nothing. It is asked as if no frame of the scope stood, with what the function takes assumed and nothing else, so no arm is in force there and none keeps a term it matched from computing; it is asked of the declaration under way all the same, and reads no field that one's module may not ([`Context::standing_on_nothing`]). It is what a split is ([`split`](super::split)): every fact proved from an argument, and none by what an arm's equation answers.
//!
//! **A fact is handed over at the spelling its equation is recorded under**, by reflexivity, which the certifier answers from the equation as it is written. The nearest comes first, the order the search opens guards' splits in, and of two under one spelling the inner one alone, which answers for it. A test that failed is handed over as its negation holding, the form the search reads.
//!
//! **A proof a fact or the bound holds is handed over too.** `List/get(xs, i) < 10` holds a proof of `i < List/length(xs)`, which an arm outside gives and nothing does here. Each is put for a variable at the proposition its place states, and two proofs of one proposition are one value, so nothing is lost by it. The variable is there for the function to check, and the search reads no fact off it ([`Hypotheses::proved`]). Which variable is the place's to say and never the term's, since the fill proves every guard by one term. The type of a local is read so too, since an arm outside may have given the proof it holds.
//!
//! **But one that rests on an arm of the term's own stays there.** In `match x != 0 | true => 10 / x > 1 | false => false end` the proof that `x` is not zero is one in that arm alone, and handed over it would be a proof of nothing. So a proof in such an arm is put for a variable only where it proves its proposition where the bound stands too ([`Hypotheses::put`]).
//!
//! **A refused bound is asked nothing while anything waits.** One in a scope that holds an unsolved metavariable, or that holds one itself, is asked again once it is solved, and may be proved then as it would be with no asking of this kind: so it is asked here only where its refusal stands. The function it stands in is none of what it waits on, though a function that calls itself is a metavariable until its body is in: that body holds the bound. What names an unsolved metavariable, a member of the recursion among them, is no hypothesis.
//!
//! **An arm shown to be reached by no value proves any bound**, as one the search refutes does: its facts contradict one another, and what follows from them follows whatever a guard is spelled as. Two numbers or two truth values the search tells apart, and two constructors the match on their equation ([`Stated::refuting`]).
//!
//! **The facts that bear on the bound are asked first** ([`bearing_on`]), and every fact only where those do not prove it. An arm deep in a record's checks holds two for each field, each taken by elaborating it and read against every other, and a bound of one field rests on two.
//!
//! **A fact long to compute is done without first.** Each is read on what a guard may spend at first, and the bound asked with those read so; one that runs out is read to its end, and the bound asked with every fact, only where it is refused without. It is no hypothesis until then, so nothing the search reads computes it.
//!
//! **What the facts say of one another is asked last.** Where one fact's scrutinee stands in another, or in the bound, `fits(g(y))` beside `g(y)` at `some(x)`, the search reads two unrelated terms. Refused so, the bound is asked once more with each statement rewritten by the others' equations ([`rewritten`]), a fact's proof carried to what it is rewritten to and the bound's back from it. Both are carried inside the function, which is handed the arm's facts and nothing made of them.
//!
//! **Where one constructor built both sides of a fact, its parts are facts too** ([`Hypotheses::take_apart`]), and so are the elements that two lists, or two runs of bytes, both begin with, and what follows them. Under `match wrap(n) | some(w)`, where `wrap(n)` computes to `some(n)`, the arm says that `w` is `n`: the match on the fact proves it, inside the function, or, where `w` was taken apart since and no variable is left to solve, or the two are runs, the function that reads the part; and it is read and rewritten by as any other is. So two matches that name one value are read as naming one, and as naming the value, each fact taken apart as its arm says it and as the others rewrite it. They are asked with once the facts read so far have refused the bound as they stand, since a name put for its value is lost to a hypothesis written over the name; and before one long to compute is read to its end, which may take all there is to spend.
//!
//! **A fact with a condition that is asked under another is told a condition at a time** ([`Hypotheses::tell_conditions`]), once all of this has refused the bound, so what is proved without it is proved as it was. The search takes a conjunction apart where each half stands by itself, and in `match x != 0 | true => 10 / x > 1 | false => false end` the second does not, so nothing is read of the two. A fact every half of which does was read, and is told nothing of ([`leans`]); and of a bound that is no comparison the search read no fact at all, so each is looked at ([`Refusal::unread_hypotheses`]). A fact comes out as it did by one arm of each match it is ([`one_arm`]), so each condition on the way, and what the last arm answers, is a fact too, by those matches written out, each with its other arm refuted by the fact:
//!
//! ```text
//! ((x: Nat, h: Holds(match x != 0 | true => 10 / x > 1 | false => false end)) -> Holds(x != 0) => match x != 0 | true => True/qed() | false => match h end end)(x, Eq/refl())
//! ```
//!
//! **It is stated as it is met, and proved where a proof names it** ([`Shown`]). A bound rests on one or two of the conditions a fact joins, and each is proved past every one before it: proved as they are met, `n` conditions would be the square of `n` matches, each arm of which computes the fact so far.
//!
//! **What is left of a fact starts again at each call that stands by itself** ([`conditions`]): it is proved from the fact by the conditions before it, and what it joins is told from it, past its own conditions alone. A check of a list leaves one such rest an element, so a condition is proved past what its own step asks, and not past every step before it. A rest is no fact to the search, which reads no more of it than it did of the whole. What is left as the conditions are written, one after another, is no local: read whole at each, it would be the square of them again. A bound the search reads nothing of is compared with it, and proved from the fact where it is that bound.
//!
//! A proof a later condition holds is put for a variable, one for every condition that holds a proof of the same proposition: so the condition stands by itself. It is proved from the fact in the same way, by the matches up to where it stood ([`in_its_cases`]), and where a proof names it as well. A hypothesis of the scope is told so as an arm's fact is, with no arm around the bound as well. So is a proof field of a value the scope holds, one level down, each a hypothesis of the function's own ([`leaning_fields`]).
//!
//! **What the scope holds as a proof is read last** ([`Hypotheses::take_held`]). An equation held is one to rewrite by as an arm's is, and one of two values of two cases refutes what stands beside it. There may be any number of them that say nothing of the bound, and each is read and rewritten by the rest, so they are read once all the arms' own facts say and every condition told has refused it, and take nothing from a bound proved without them. All of them are: which bear on the bound is told only by what they lead to, and a contradiction among them bears on any. What the scope's values say of their indices ([`said_of_indices`]) comes after even that, each on an allowance of its own, since a value may be long to compute.
//!
//! **An arm left out is asked for last over the fields of its structures** ([`Hypotheses::by_fields`]). Where an arm's facts say that `s.t` is `node(s)`, no value reaches it, and no two of its facts say so by two cases. With `s` read as the literal of its fields the fact is that `t` is `node(S { q = q, t = t })`, a variable in its own value, which the match on it refutes. So inside the function, where no arm is in force, stands one of the fields:
//!
//! ```text
//! ((s: S(T), h: Eq()(s.t, T/node(s))) -> False => ((q: Nat, t: T, h: Eq()(t, T/node(S { q = q, t = t }))) -> False => match h end)(s.q, s.t, h))(s, Eq/refl())
//! ```
//!
//! The fact is handed over as its arm spells it, as every other is, and from there a structure is one with the literal of its fields. It is asked of an empty proposition alone: what an arm left out asks for, a claim that computes to `false`, and the contradiction asked for in place of a claim the search reads nothing in, once and of the claim whole. Facts no value meets prove a comparison too, which is not asked so, since every refused one would pay for the asking.
//!
//! **A claim no asking proved is asked over a name for what a call cannot be opened at** ([`Hypotheses::by_names`]). `val(n, v, s)` matches on `v: Vect(n)`, and an arm of that match says what `n` is, which it can of a variable and not of `y + z`: so `val(y + z, v, s)` is a term, and what it computes to is none. What the search writes through it does not check, and a hypothesis that is such a call is not read. Over a name it is read as any call is:
//!
//! ```text
//! ((m: Nat, e: Eq()(m, y + z), v: Vect(m), s: Nat) -> Holds(s <= val(m, v, s) + s) => proof)(y + z, Eq/refl(), v, s)
//! ```
//!
//! Each parameter that names the expression in its type is taken over the name, and the equation keeps what the name is, as a hypothesis of its own.
//!
//! **It answers a proof or leaves the refusal as it was found**, but for the values it names: those of the search that read nothing of a fact are ones the fact may rule out, and are told as the search over its conditions found them, or not at all where that one could not say ([`Refusal::read_again`]), or where the conditions of a guard no function takes, or of a field of a value no local names, were to be told ([`leaves_untold`]). What the scope's values say of their indices may rule them out too, so those of the search asked last with it are told where no condition was told ahead of it, and none where one was, neither search having read all there is. Nor is any told where the asking ran out, a search it was still to make having read more. What names a member of the recursion it is asked in leaves the refusal as it was found too, and so does what does not check, which is a mistake of what is written here and is said beside the refusal. It is asked beside the declaration's budget, on an allowance all the declaration's bounds share ([`HYPOTHESES_PART`](crate::HYPOTHESES_PART)), and one run out is said beside the refusal: it is no evidence that the bound does not follow.

use {
    super::{
        Again, Carried, Conclusion, Entailed, Equation, Layout, OneArm, Origin, Part, REWRITES,
        Refusal, Stated, Statement, ToldConditions, Trivial, bound, calls, case_of, converted,
        elaborates, eliminate, entail_part, equation_of, field_read, held_as, holds, in_scope,
        judged, layout, leans, literal_of, negated_by, one_arm, qed, reduces_to_false,
        reflexivity_of, rewritten, said_of_indices, settled_first, size, stands, stated,
        statements, submit, trivially_inhabited, truth_value_of, unfolding, unfoldings,
        written_arm,
    },
    crate::{
        Binders, Context, Error, HeldFrames, Mode, Opened, PartAtType, children,
        each_behind_what_it_names, is_prop, keeps_the_type_of, reduce_with, refine_case,
        synth_neutral, with_parts_at_types, zonk_solved_term_metas,
    },
    curios_common::{Plicity, recurse},
    curios_core::{
        Atom, Bound, Build, Entry, Exhaustion, Free, Global, Intrinsic, Probe, Proj, Sequence,
        Subterm, Term, Traverse, Variant, Visit, value_former,
    },
    curios_surface::{Lowered, LoweredElements, LoweredPattern, LoweredSlot, Matrix, embed},
    curios_tracing::profile,
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
        iter, mem,
    },
};

/// An equation in force, a scrutinee and its case, each as the certifier is handed it.
#[derive(Clone)]
struct Fact {
    scrutinee: Term,
    case: Term,
    /// What the scrutinee computes to, which is what of it stands in what a call computes to.
    computed: Term,
    /// What each call standing in the scrutinee computes to ([`unfoldings`]).
    unfolded: Vec<Term>,
    /// The variable it is assumed as at every asking, so that what one leaves unread the next is told.
    held: Free,
}

impl Fact {
    /// Whether what `other` matched stands in what this fact did, as it is written or in what a call of it computes to: `p.age` in `valid(p)`, whose body matches on it.
    fn holds(&self, other: &Fact) -> bool {
        stands_in(&self.scrutinee, &other.scrutinee)
            || self
                .unfolded
                .iter()
                .any(|term| stands_in(term, &other.scrutinee) || stands_in(term, &other.computed))
    }
}

/// A parameter of the function, beside what it is applied to where the bound stands.
struct Parameter {
    binder: Free,
    type_: Term,
    argument: Term,
    /// The local whose proof field it is, and that field as the search tells one, where it is one ([`leaning_fields`]).
    field: Option<(Free, Origin)>,
}

impl Parameter {
    /// The local of the scope it is, which is applied to itself, or whose field it is. `None` for a proof put for a variable, a fact of an arm and what a value says of its indices.
    fn local(&self) -> Option<Free> {
        match &self.field {
            Some((of, _)) => Some(*of),
            None => (self.argument == Term::free_var(&self.binder)).then_some(self.binder),
        }
    }
}

/// What a value of the scope says, a hypothesis of the function's own beside its locals: what its indices do ([`said_of_indices`]), or a proof field of it ([`leaning_fields`]).
#[derive(Clone)]
struct Stating {
    /// The variable it is assumed as at every asking, as a [`Fact`]'s is.
    binder: Free,
    statement: Term,
    /// Its proof where the bound stands.
    proof: Term,
    /// [`Parameter::field`].
    field: Option<(Free, Origin)>,
}

/// How an asking reads what the facts say.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Reading {
    /// As their arms say it.
    Whole,
    /// What they say of the parts of their values too.
    Parts,
    /// All of that, and once it has refused the bound, what the scope holds as a proof ([`Hypotheses::take_held`]).
    Held,
    /// That over the fields of each value they read a field off, and nothing else: what the others prove is proved by then.
    Fields,
}

/// A proof of `bound` from the facts in force as hypotheses, and from those of the scope the search that ended in `refusal` left unread; or `None`, `refusal` told what asking for one came to. It is told nothing where the bound is not asked: no fact is in force and nothing was left unread, or the bound or its scope waits on a metavariable.
///
/// **A search that read no fact left every one unread** ([`Refusal::unread_hypotheses`]): of a bound that is no comparison, as `every(rest, p)` is none, it asks only whether a fact states it. A check of a list gives the check of its rest to the step after by its last condition, which is told as any other is.
pub fn from_hypotheses(
    context: &mut Context,
    bound: &Term,
    refusal: &mut Refusal,
) -> Result<Option<Term>, Error> {
    let mut unread = refusal.unread_hypotheses();
    let in_an_arm = context.visible_scrutinee_entries().next().is_some();
    // Asked again for the asking under way, a bound would be read off the same scope.
    if context.is_on_hypotheses() {
        return Ok(None);
    }
    let frames = context.hold_frames();
    if context.any_unsolved_past_its_group(frames.terms().chain([bound])) {
        return Ok(None);
    }

    profile!("entailment::from_hypotheses");
    let recorded = context.checked_mark();
    // Whether a proof was found whose function does not stand ([`Left::Unapplied`]).
    let mut unapplied = false;
    // Whether something that may rule the values out was told to no search, or not to the one that found them ([`leaves_untold`]).
    let mut untold = false;
    // The refusal of the search that read the most, where one read more than the search that ended in `refusal`.
    let mut left: Option<Box<Refusal>> = None;
    // What asking over a name for what a call cannot be opened at came to.
    let mut naming = Naming::default();
    let ask_again = |context: &mut Context| {
        let Some(bound) = read_by_value(context, bound)? else {
            return Ok(None);
        };
        if context.any_unsolved([&bound]) {
            return Ok(None);
        }
        let equations = in_force(context);
        let locals = locals(context)?;
        let held = any_equation(context, &locals)?;
        let said = RefCell::new(Vec::new());
        let ask = |context: &mut Context,
                   facts: &[Fact],
                   reading: Reading,
                   unread: Option<&HashSet<Free>>| {
            let asked = context.kept_where(
                |context| {
                    context.standing_on_nothing(|context| {
                        context.with_frame(|context| {
                            Hypotheses::over(context, &locals, &frames, recorded)?
                                .saying(context, &said.borrow())?
                                .asked(context, facts, &bound, reading, unread)
                        })
                    })
                },
                Result::is_ok,
            )?;
            if asked.is_err() {
                context.truncate_checked(recorded);
            }

            Ok::<_, Error>(asked)
        };
        let bearing_first = |context: &mut Context,
                             facts: &[Fact],
                             reading: Reading,
                             unread: Option<&HashSet<Free>>| {
            let bearing = bearing_on(facts, &bound);
            if !bearing.is_empty()
                && bearing.len() < facts.len()
                && let Ok(proof) = ask(context, &bearing, Reading::Whole, unread)?
            {
                return Ok(Ok(proof));
            }

            ask(context, facts, reading, unread)
        };
        // What an asking reads that may be the last: the one over the facts quickly read may be, where reading the others spends the allowance.
        let widest = match held {
            true => Reading::Held,
            false => Reading::Parts,
        };

        let part = context.first_allowance();
        let mut facts = context.standing_on_nothing(|context| {
            let mut facts = Vec::with_capacity(equations.len());
            for equation in &equations {
                facts.extend(read_within(context, part, equation)?);
            }

            Ok::<_, Error>(facts)
        })?;
        if facts.len() < equations.len() {
            if !facts.is_empty()
                && let Ok(proof) = bearing_first(context, &facts, widest, None)?
            {
                return Ok(Some(proof));
            }
            facts = context.standing_on_nothing(|context| {
                equations
                    .iter()
                    .map(|equation| read(context, equation))
                    .collect::<Result<_, _>>()
            })?;
        }

        if in_an_arm {
            match bearing_first(context, &facts, Reading::Parts, None)? {
                Ok(proof) => return Ok(Some(proof)),
                Err(Left::Refused(left)) => {
                    unread = unread
                        .zip(left.unread_hypotheses())
                        .map(|(unread, left)| &unread | &left);
                }
                Err(Left::Unapplied) => unapplied = true,
                Err(Left::Unasked) => {}
            }
        }
        let mut unread = match unread {
            Some(unread) => unread,
            None => context.standing_on_nothing(|context| deciding(context, &locals, &facts))?,
        };
        let fields = leaning_fields(context)?;
        unread.extend(fields.iter().map(|field| field.binder));
        // The conditions before any equation held as a proof, of which there may be any number, and one allowance pays for both.
        if !unread.is_empty() || held {
            // A field told is held as an equation is, whatever else the scope holds.
            let reading = match fields.is_empty() {
                true => widest,
                false => Reading::Held,
            };
            said.replace(fields.clone());
            match bearing_first(context, &facts, reading, Some(&unread))? {
                Ok(proof) => return Ok(Some(proof)),
                Err(Left::Refused(refused)) => left = Some(refused),
                Err(Left::Unapplied) => unapplied = true,
                Err(Left::Unasked) => {}
            }
        }

        // What the scope's values say of their indices is worked out once all of that has refused the bound: a bound proved without it pays nothing for it, however long one of them is to compute.
        let mut stating = Vec::new();
        for (statement, proof) in said_of_indices(context, &bound)? {
            if let Some(statement) = read_by_value(context, &statement)? {
                stating.push(Stating {
                    binder: context.fresh(None),
                    statement,
                    proof,
                    field: None,
                });
            }
        }
        if !stating.is_empty() {
            said.replace(stating);
            // What an index says is held as an equation is, and rewritten by nowhere else.
            match bearing_first(context, &facts, Reading::Held, None)? {
                Ok(proof) => return Ok(Some(proof)),
                // This one was told no condition, so where the one before it was, neither read all there is.
                Err(Left::Refused(refused)) => match left.is_none() {
                    true => left = Some(refused),
                    false => untold = true,
                },
                Err(Left::Unapplied) => unapplied = true,
                Err(Left::Unasked) => {}
            }
        }

        // What a case left to no arm asks for is empty, as is a claim that computes to `false` and the contradiction asked for in place of one the search reads nothing in, and it is asked once more over the fields.
        let empty = match trivially_inhabited(context, &bound)? {
            Trivial::Proof(_) => false,
            Trivial::Reduct(reduct) => reduces_to_false(context, &reduct),
        };
        if empty {
            match ask(context, &facts, Reading::Fields, None)? {
                Ok(proof) => return Ok(Some(proof)),
                Err(Left::Unapplied) => unapplied = true,
                Err(Left::Refused(_) | Left::Unasked) => {}
            }
        }

        // Over names for what the calls standing in all of that cannot be opened at, with every fact and all the scope's values say.
        let mut stating = said.take();
        for field in fields.iter() {
            if !stating.iter().any(|told| told.binder == field.binder) {
                stating.push(field.clone());
            }
        }
        naming = context.kept_where(
            |context| {
                context.standing_on_nothing(|context| {
                    context.with_frame(|context| {
                        Hypotheses::over(context, &locals, &frames, recorded)?
                            .saying(context, &stating)?
                            .by_names(context, &facts, &bound, &unread)
                    })
                })
            },
            |naming| naming.proof.is_some(),
        )?;
        if let Some(proof) = naming.proof.take() {
            return Ok(Some(proof));
        }
        context.truncate_checked(recorded);
        unapplied |= naming.unapplied;

        // What serves the report alone is asked once nothing is left that may prove the bound, and spends nothing that could. Where it takes more than is left, every search was made all the same, and what was not found out is whether the values are ruled out.
        let ruled_out = left
            .as_mut()
            .map_or(Ok(()), |left| left.leave_what_an_arm_computes(context))
            .and_then(|()| leaves_untold(context, refusal, &locals, &fields));
        untold |= match ruled_out {
            Err(error) if error.is_exhausted() => true,
            ruled_out => ruled_out?,
        };
        // Past what the first search read, that one was told what the scope's values say of their indices and nothing else. Where it names no value, those the first found stand, if none of that says anything of them.
        if unread.is_empty()
            && fields.is_empty()
            && left
                .as_ref()
                .is_some_and(|left| matches!(left.conclusion(), Conclusion::Unvalued))
        {
            let says = match says_of(context, &stating, &refusal.found()) {
                Err(error) if error.is_exhausted() => true,
                says => says?,
            };
            if !says {
                left = None;
            }
        }

        Ok::<_, Error>(None)
    };
    let asked = context.kept_where(|context| context.on_hypotheses(ask_again), Option::is_some);
    let asked = match asked {
        Ok(Some(proof)) => Ok(Some(proof)),
        Ok(None) => {
            refusal.asked_again(match naming.ran_out {
                true => Again::RanOut(context.first_allowance()),
                false => Again::Refused,
            });
            if let Some(left) = left {
                refusal.read_again(*left);
            }
            // A call too long to open over a name may rule the values out only through a fact the search did not read.
            if unapplied || untold || (naming.ran_out && !refusal.read_every_fact()) {
                refusal.name_no_value();
            }

            Ok(None)
        }
        Err(error) if error.is_exhausted() => {
            refusal.asked_again(Again::RanOut(context.hypotheses_allowance()));
            // A search was still to be made, and what it was to read may rule the values out: a condition, or what the scope's values say of their indices.
            if let Some(left) = left {
                refusal.read_again(*left);
            }
            refusal.name_no_value();

            Ok(None)
        }
        Err(error) => Err(error),
    };
    if let Some(call) = naming.call {
        refusal.leave_unopened(call);
    }
    match &asked {
        // The binders the proof reads are used, though the author wrote no reference to them.
        Ok(Some(proof)) => context.credit(proof),
        Ok(None) | Err(_) => context.truncate_checked(recorded),
    }

    asked
}

/// Whether one of `said`, what the scope's values say of their indices, may say anything of `atoms`: one of them stands in the equation, or holds a side of it, which the other may be put for.
fn says_of(context: &mut Context, said: &[Stating], atoms: &[Term]) -> Result<bool, Error> {
    let family = Global::Authored(context.syntax().equality.family.authored());
    for Stating { statement, .. } in said {
        let reduced = reduce_with(context, statement)?;
        let Some([_, this, that]) = equation_of(family, &reduced) else {
            return Ok(true);
        };
        if atoms
            .iter()
            .any(|atom| stands_in(&reduced, atom) || stands_in(atom, this) || stands_in(atom, that))
        {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Whether something that the search ending in `refusal` left unread joins a condition to one asked under it ([`leans`]) and is told to no search, so that it may rule out the values any of them finds: a guard that names a local that is none of `locals`, as a member of the recursion being elaborated is none, which no function takes, or a proof field that is none of `fields`, as one of a value no local names is none.
///
/// **One that joins nothing so leaves the values named**, as `odd(m)` beside `f(m) < 5` does where nothing is known of `odd`: it had no condition to be told, and the refusal says that it was not read.
///
/// The guard is asked of as the search read it, in the scope as it is: spelled as it was written, its own equation answers it.
fn leaves_untold(
    context: &mut Context,
    refusal: &Refusal,
    locals: &[(Free, Term)],
    fields: &[Stating],
) -> Result<bool, Error> {
    for (from, statement) in refusal.unread() {
        let untold = match from {
            Origin::Guard {
                written,
                case,
                reduct,
            } => {
                let taken = context
                    .certifier_spelling(written.held())
                    .mentions()
                    .locals()
                    .all(|named| locals.iter().any(|(local, _)| local == named));

                !taken && leans(context, reduct.held(), *case)?
            }
            Origin::Field(..) => {
                let told = fields
                    .iter()
                    .filter_map(|told| told.field.as_ref())
                    .any(|(_, field)| field == from);

                !told && states_a_leaning_one(context, statement.held())?
            }
            _ => false,
        };
        if untold {
            return Ok(true);
        }
    }

    Ok(false)
}

/// The scrutinee and the case of each equation in force, nearest first. Of two under one spelling the inner one alone, which answers for it: the outer is handed over by nothing where the bound stands.
fn in_force(context: &Context) -> Vec<(Term, Term)> {
    let mut met = HashSet::new();

    context
        .visible_scrutinee_entries()
        .map(|(_, entry)| (entry.original.clone(), entry.value.clone()))
        .collect::<Vec<_>>()
        .into_iter()
        .map(|(scrutinee, case)| {
            (
                context.certifier_spelling(&scrutinee),
                context.certifier_spelling(&case),
            )
        })
        .filter(|(scrutinee, case)| !context.any_unsolved([scrutinee, case]))
        .filter(|(scrutinee, _)| met.insert(scrutinee.hash_up_to_universes()))
        .collect()
}

/// The fact an equation in force is, its scrutinee and the calls in it computed. Read where no equation is in force, and beside the others there: one guard is often a call of another, and what one reading computed answers the next.
fn read(context: &mut Context, (scrutinee, case): &(Term, Term)) -> Result<Fact, Error> {
    let unfolded = unfoldings(context, scrutinee)?
        .into_iter()
        .map(|(_, unfolded)| unfolded)
        .collect();

    Ok(Fact {
        scrutinee: scrutinee.clone(),
        case: case.clone(),
        computed: reduce_with(context, scrutinee)?,
        unfolded,
        held: context.fresh(None),
    })
}

/// [`read`], on no more than `part` of what asking again has left: `None` where that is not enough, nothing it solved left behind.
fn read_within(
    context: &mut Context,
    part: u64,
    equation: &(Term, Term),
) -> Result<Option<Fact>, Error> {
    let fact = context.kept_where(
        |context| context.on_part(part, |context| read(context, equation)),
        |_| true,
    );

    match fact {
        Ok(fact) => Ok(Some(fact)),
        Err(error) if error.is_exhausted() => Ok(None),
        Err(error) => Err(error),
    }
}

/// The facts of `facts` that bear on `bound`, in the order they are in: each that names a variable an arm bound which the bound names, or which a fact taken before it does, and each in which the scrutinee of one taken stands ([`Fact::holds`]). None where the bound names no such variable.
///
/// What is asked first, since an arm deep in a record's checks holds a fact for each field and a bound rests on those of one. A choice and no verdict: a bound these do not prove is asked with every fact.
fn bearing_on(facts: &[Fact], bound: &Term) -> Vec<Fact> {
    let named = |term: &Term| term.mentions().locals().copied().collect::<HashSet<_>>();
    let bound_by_an_arm = facts
        .iter()
        .flat_map(|fact| named(&fact.case))
        .collect::<HashSet<_>>();
    let mut reached = &named(bound) & &bound_by_an_arm;
    let mut taken = vec![false; facts.len()];
    loop {
        let next = facts.iter().enumerate().position(|(at, fact)| {
            let names = &named(&fact.scrutinee) | &named(&fact.case);
            !taken[at]
                && (!names.is_disjoint(&reached)
                    || facts
                        .iter()
                        .zip(&taken)
                        .any(|(other, &taken)| taken && fact.holds(other)))
        });
        let Some(at) = next else {
            break;
        };
        taken[at] = true;
        let names = &named(&facts[at].scrutinee) | &named(&facts[at].case);
        reached.extend(&names & &bound_by_an_arm);
    }

    facts
        .iter()
        .zip(taken)
        .filter(|(_, taken)| *taken)
        .map(|(fact, _)| fact.clone())
        .collect()
}

/// Whether `part` stands in `term`, universe levels apart: two uses of one definition are at levels of their own.
fn stands_in(term: &Term, part: &Term) -> bool {
    let wanted = part.hash_up_to_universes();
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    while let Some(at) = pending.pop() {
        if at.hash_up_to_universes() == wanted {
            return true;
        }
        if read.insert(at.identity()) {
            pending.extend(children(&at));
        }
    }

    false
}

/// The terms a field is read off in `terms`, each once and in the order the terms are read in.
fn read_off(mut terms: Vec<Term>) -> Vec<Term> {
    let (mut read, mut met) = (HashSet::new(), HashSet::new());
    let mut found = Vec::new();
    while let Some(at) = terms.pop() {
        // Held by the term and not by its address, which a term let go of hands on to another.
        if !read.insert(at.clone()) {
            continue;
        }
        if let Subterm::Proj(Proj { head, .. }) = &*at
            && head.reach() == 0
            && met.insert(head.clone())
        {
            found.push(head.clone());
        }
        terms.extend(children(&at));
    }

    found
}

/// A value an arm holds to a case at another type than the one it was declared at.
struct HeldApart {
    value: Free,
    /// The names that stand for it and keep the type it was declared at ([`keeps_the_type_of`]), of which the first is written for all.
    names: Vec<Free>,
}

/// Each value of the scope an arm holds to a case at another type, where a name keeps the one it was declared at. A proof is none: it is a hypothesis under every name it has.
fn held_apart(context: &mut Context) -> Result<Vec<HeldApart>, Error> {
    let mut apart = Vec::<HeldApart>::new();
    if !context.holds_a_case_apart() {
        return Ok(apart);
    }
    for (name, type_) in context.locals_past_its_group() {
        let Some(value) = keeps_the_type_of(context, &name) else {
            continue;
        };
        if is_prop(context, &type_)? {
            continue;
        }
        match apart.iter_mut().find(|held| held.value == value) {
            Some(held) => held.names.push(name),
            None => apart.push(HeldApart {
                value,
                names: vec![name],
            }),
        }
    }

    Ok(apart)
}

/// `statement` as the certifier is handed it, each local's value put for it. Where that states nothing, as `P(g(xs, v))` does in an arm on `v` whose case is at another type than `v` was declared at, it is read with the name that keeps the declared type left standing ([`HeldApart`]), which is how the arm spells what was said of `v`. `None` where neither states anything.
fn read_by_value(context: &mut Context, statement: &Term) -> Result<Option<Term>, Error> {
    let read = context.certifier_spelling(statement);
    if read == *statement || !context.holds_a_case_apart() || elaborates(context, &embed(&read))? {
        return Ok(Some(read));
    }

    let mut aside = Vec::new();
    let mut back = Vec::new();
    for held in held_apart(context)? {
        let standing = context.fresh(None);
        aside.extend(
            held.names
                .iter()
                .map(|name| (*name, Term::free_var(&standing))),
        );
        back.push((standing, Term::free_var(&held.names[0])));
    }
    let written = zonk_solved_term_metas(context, statement).substitute(&aside);
    let named = context.certifier_spelling(&written).substitute(&back);
    let states = named != read && elaborates(context, &embed(&named))?;

    Ok(states.then_some(named))
}

/// The locals a hypothesis may name, each behind those its type names and otherwise in scope order, each beside its type as the certifier is handed it. A local definition and a variable an arm solved are read by value, so neither is one, but for a name that keeps the declared type of a value held to a case at another ([`HeldApart`]), which stands where it is bound itself, ahead of what an arm says of the value, the value being bound again after that, and for a definition that is a proof: what it proves is a hypothesis, and which proof it is says nothing. A member of the recursion being elaborated is none ([`Context::locals_past_its_group`]), and a local whose type holds an unsolved metavariable is no hypothesis.
fn locals(context: &mut Context) -> Result<Vec<(Free, Term)>, Error> {
    let apart = held_apart(context)?;
    let mut locals = Vec::new();
    for (name, type_) in context.locals_past_its_group() {
        let by_value = match context.definition_body(&name).is_some() {
            true => !is_prop(context, &type_)?,
            false => context.refinement_of(&name).is_some(),
        };
        if by_value && !apart.iter().any(|held| held.names[0] == name) {
            continue;
        }
        // A type that is a match on what an arm is of is that arm's case here, where the arm is in force, and a stuck match where it is a hypothesis.
        let case = match &*type_ {
            Subterm::Match(_) | Subterm::Let(_) => {
                context.within_first_allowance(&type_, |context| reduce_with(context, &type_))?
            }
            _ => None,
        };
        let type_ = case.unwrap_or(type_);
        if let Some(type_) = read_by_value(context, &type_)?
            && !context.any_unsolved([&type_])
        {
            locals.push((name, type_));
        }
    }

    // An arm binds again what it re-types, behind what already names it, and each name is held here once.
    Ok(each_behind_what_it_names(locals))
}

/// Whether one of `locals` is held at an equation.
fn any_equation(context: &mut Context, locals: &[(Free, Term)]) -> Result<bool, Error> {
    let family = Global::Authored(context.syntax().equality.family.authored());
    for (_, type_) in locals {
        let reduced =
            context.within_first_allowance(type_, |context| reduce_with(context, type_))?;
        if reduced.is_some_and(|reduced| equation_of(family, &reduced).is_some()) {
            return Ok(true);
        }
    }

    Ok(false)
}

/// Each of `locals` and of `facts` that states how a decision came out, by the variable it is: what may be told a condition at a time ([`Hypotheses::tell_conditions`]).
fn deciding(
    context: &mut Context,
    locals: &[(Free, Term)],
    facts: &[Fact],
) -> Result<HashSet<Free>, Error> {
    let mut deciding = facts
        .iter()
        .filter(|fact| fact.case.as_bool().is_some())
        .map(|fact| fact.held)
        .collect::<HashSet<_>>();
    for (name, type_) in locals {
        if truth_value_of(context, type_)?.is_some() {
            deciding.insert(*name);
        }
    }

    Ok(deciding)
}

/// Each proof field of a value the scope holds that joins a condition to one asked under it ([`leans`]), as the search reads it, one level down ([`statements`]). It says no more of such a one than of a hypothesis, and a value is no hypothesis whose conditions could be told: the field is held as one of its own, applied to what reads it off the value.
///
/// One that joins nothing so is read off its value whole, and is none of these. One of a value no local names is none either, as `made(0).ok` is where nothing binds `made(0)`.
fn leaning_fields(context: &mut Context) -> Result<Vec<Stating>, Error> {
    let mut leaning = Vec::new();
    for (name, type_) in context.locals_past_its_group() {
        for Statement {
            stated,
            proof,
            origin,
        } in statements(context, &name, &type_)?
        {
            if !matches!(origin, Origin::Field(..)) {
                continue;
            }
            let Some(statement) = read_by_value(context, &stated)? else {
                continue;
            };
            if context.any_unsolved([&statement])
                || !context
                    .standing_on_nothing(|context| states_a_leaning_one(context, &statement))?
            {
                continue;
            }
            if let Some(proof) = submit(context, &proof, &stated)? {
                leaning.push(Stating {
                    binder: context.fresh(None),
                    statement,
                    proof,
                    field: Some((name, origin)),
                });
            }
        }
    }

    Ok(leaning)
}

/// Whether `statement` states how a decision came out that joins a condition to one asked under it ([`leans`]).
fn states_a_leaning_one(context: &mut Context, statement: &Term) -> Result<bool, Error> {
    match came_out(context, statement)? {
        Some((decision, holds)) => leans(context, &decision, holds),
        None => Ok(false),
    }
}

/// The decision `statement` states, and how it came out, or `None` where it states none.
fn came_out(context: &mut Context, statement: &Term) -> Result<Option<(Term, bool)>, Error> {
    let family = Global::Authored(context.syntax().equality.family.authored());
    let reduced = reduce_with(context, statement)?;
    let Some([_, decision, case]) = equation_of(family, &reduced) else {
        return Ok(None);
    };
    let came = reduce_with(context, case)?.as_bool();

    Ok(came.map(|holds| (decision.clone(), holds)))
}

/// What `fact` says by holding the negation of a decision: that the decision is `false`, as an arm whose test failed is held as well ([`Hypotheses::equations`]). It is of the fact it is read off, so neither rewrites the other. `None` where the fact holds no negation.
fn given_false(context: &mut Context, fact: &Stated) -> Result<Option<Stated>, Error> {
    let Some((decision, true)) = came_out(context, &fact.statement)? else {
        return Ok(None);
    };
    let Some(negated) = negated_by(context, &decision)? else {
        return Ok(None);
    };
    let fails = Term::intrinsic(Intrinsic::Bool(false));
    let written = equation(context, &negated, &fails);
    let Some(statement) = stated(context, &written)? else {
        return Ok(None);
    };
    let statement = zonk_solved_term_metas(context, &statement);

    // By the split that proves it of every decision, over a variable for the reason `split` gives.
    let [any, denied] = [(); 2].map(|()| context.fresh(None));
    let refl = super::global(context.syntax().equality.refl);
    let motive = Lowered::hole(context.mint_metavar());
    let absurd = eliminate(context, Lowered::free_var(&denied));
    let cases = Lowered::bool_match(
        Lowered::free_var(&any),
        motive,
        Lowered::apply(refl, Vec::<Lowered>::new()),
        absurd,
    );
    let answer = equation(context, &Term::free_var(&any), &fails);
    let body = bound(context, answer, cases);
    let denies = case_of(context, Lowered::free_var(&any), false);
    let proof = Lowered::apply(
        Lowered::func(
            [
                (any, Lowered::intrinsic(Intrinsic::BoolType)),
                (denied, denies),
            ],
            body,
        ),
        [embed(&negated), embed(&fact.proof)],
    );

    Ok(submit(context, &proof, &statement)?.map(|proof| Stated {
        statement,
        proof,
        ..fact.clone()
    }))
}

/// What an asking that answers no proof leaves ([`Hypotheses::asked`]).
enum Left {
    /// Nothing: nothing was told, and the bound was not asked.
    Unasked,
    /// The refusal of the search over what it was asked with.
    Refused(Box<Refusal>),
    /// A proof whose function does not stand: a condition it names is not proved from its fact, or it calls a member of the recursion being elaborated. The bound follows from the facts all the same, so values another search found for it are ones a fact rules out.
    Unapplied,
}

/// What asking over a name for each expression a call cannot be opened at came to ([`Hypotheses::by_names`]).
#[derive(Default)]
struct Naming {
    proof: Option<Term>,
    /// Whether a proof was found whose function does not stand, as [`Left::Unapplied`]'s does not.
    unapplied: bool,
    /// The first call no name opens, and the expression it is opened at.
    call: Option<[Term; 2]>,
    /// Whether a call was too long to ask of.
    ran_out: bool,
}

/// Why a call cannot be opened as it stands ([`Hypotheses::stopped_at`]).
enum Unopened {
    /// A name for each expression it is opened at does not help: the one a report names.
    At(Term),
    /// It opens over a name for each of these.
    Over(Vec<Expression>),
}

/// An argument a call is opened at that is no variable and is built by no constructor, so that an arm of what the call computes to can say nothing of it, and the type it stands at. A number or a text written out is one: an arm it rules out may still hold a proof that does not check there.
#[derive(Clone)]
struct Expression {
    term: Term,
    type_: Term,
}

impl Expression {
    /// Whether the two are one, universe levels apart: two uses of one definition are at levels of their own.
    fn is(&self, other: &Expression) -> bool {
        self.term.hash_up_to_universes() == other.term.hash_up_to_universes()
    }
}

/// What a function over names puts for what the one around it is handed ([`Hypotheses::over_names`]).
#[derive(Default)]
struct Named {
    /// The name of each expression, by the expression's form, levels apart. Another term under one of them would make a function that does not check.
    names: HashMap<u64, Term>,
}

impl Named {
    /// `term` over the names.
    fn put(&self, term: &Term) -> Term {
        if let Some(name) = self.names.get(&term.hash_up_to_universes()) {
            return name.clone();
        }
        let names = self.names.clone();

        term.traverse(&mut Visit::rewriting_shared(Box::new(
            move |_, part: &Term| names.get(&part.hash_up_to_universes()).cloned(),
        )))
    }
}

/// Whether a match stands anywhere in `term`.
fn holds_a_match(term: &Term) -> bool {
    let mut read = HashSet::new();
    let mut pending = vec![term.clone()];
    while let Some(part) = pending.pop() {
        if matches!(&*part, Subterm::Match(_)) {
            return true;
        }
        if read.insert(part.identity()) {
            pending.extend(children(&part));
        }
    }

    false
}

/// Each argument `call` would be opened at that a name may stand for ([`Expression`]), once each: no proof, any of which is the one value, and no type, which no arm says anything of.
fn expressions_of(context: &mut Context, call: &Term) -> Result<Vec<Expression>, Error> {
    let Subterm::Apply(apply) = &**call else {
        return Ok(Vec::new());
    };
    let open = apply
        .params()
        .filter(|argument| {
            !matches!(&***argument, Subterm::Var(_))
                && !argument.is_literal()
                && !value_former(argument)
        })
        .collect::<Vec<_>>();
    if open.is_empty() {
        return Ok(Vec::new());
    }
    // One no type is read off is given no name.
    let typed = context
        .parts_at_types(call)
        .probed()
        .map_err(|refusal| Error::reduce_exhausted(call.clone(), refusal))?
        .unwrap_or_default();
    let mut expressions = Vec::<Expression>::new();
    for term in open {
        let type_ = typed
            .iter()
            .find(|(identity, _)| *identity == term.identity());
        let Some((_, type_)) = type_ else {
            continue;
        };
        let expression = Expression {
            term: term.clone(),
            type_: type_.clone(),
        };
        if !matches!(&**type_, Subterm::Sort(_))
            && !is_prop(context, type_)?
            && !expressions.iter().any(|known| known.is(&expression))
        {
            expressions.push(expression);
        }
    }

    Ok(expressions)
}

/// What the function takes: the locals, each proof put for a variable, and each fact.
struct Hypotheses<'f> {
    /// The parameters that are what the scope holds: its locals, and what its values say ([`Stating`]).
    held: Vec<Free>,
    /// Whether its values say anything the search that refused the bound did not read.
    says: bool,
    /// What was recorded where the asking began: what it elaborates on the way to the function is no part of the program but where the function holds it.
    recorded: usize,
    /// The frames the bound stands on, where the function is applied.
    around: &'f HeldFrames,
    parameters: Vec<Parameter>,
    replaced: Vec<Replaced>,
    /// Each fact taken.
    taken: Vec<Taken>,
    /// Each fact a part of which no equation states, what stands there on either side being of two types.
    unstated: Vec<Stated>,
    /// Each condition told of a hypothesis, each rest of one, each proof one of them holds and each fact rewritten: a local of the function's own, in the order they were met, each shown from those before it.
    told: Vec<Told>,
    /// The variable put for a proof a condition holds, by what the place it was met at states, as that is written ([`Hypotheses::put_past`]).
    held_at: HashMap<Term, Free>,
    /// What is left of a hypothesis past some of its conditions, written out, beside the local it is told of ([`Rest::Written`]).
    left: Vec<(Free, Condition)>,
}

/// A proof met, the proposition the place it stands at states, and the variable put for it there.
struct Replaced {
    proof: Term,
    type_: Term,
    binder: Free,
}

/// A fact taken: its scrutinee and its case, two terms of `carrier`, and the parameter that holds it.
struct Taken {
    scrutinee: Term,
    case: Term,
    carrier: Term,
    held: Free,
}

/// A condition a fact came out as it did by, or what the arm it came to answers, or a rest of the fact that joins more and stands by itself: a decision, how it came out, and the cases it stands in of what it is a condition of, outermost first.
struct Condition {
    decision: Term,
    holds: bool,
    /// The rest it is a condition of, by its place among those found, and `None` for the fact.
    of: Option<usize>,
    cases: Vec<(Term, bool)>,
    /// Which rest of the fact it is, and `None` where it is a condition.
    rest: Option<Rest>,
}

/// What is left of a fact past some of its conditions, where it joins more.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Rest {
    /// A call that stands by itself: told, for what it joins to be told from.
    Called,
    /// Conditions written one after another: no local, and compared with a bound the search reads nothing of ([`Hypotheses::proved`]).
    Written,
}

/// What is told of a fact: the local it is, its statement, and what shows it from the locals before.
struct Told {
    binder: Free,
    statement: Term,
    shown: Shown,
}

/// What shows a thing told.
enum Shown {
    /// A condition of what the local `of` holds, `hypothesis` or a rest of it, which the search reads. Its proof is written where the function names it ([`Hypotheses::applied`]).
    Past {
        hypothesis: Free,
        of: Free,
        condition: Condition,
    },
    /// The proof, of what the search is to read nothing of: a rest, or a proof a condition holds in an arm of its own.
    Proof(Term),
    /// A proof a condition holds, as it holds it in `cases` of what the local `of` does, which the search is to read nothing of either. It is proved past them where the function names it ([`Hypotheses::applied`]).
    Within {
        of: Free,
        cases: Vec<(Term, bool)>,
        proof: Term,
    },
    /// The proof, of a fact as the others rewrite it, or of a part of one, which the search reads.
    Rewritten(Term),
}

impl<'f> Hypotheses<'f> {
    /// A function of nothing yet, for a bound that stands on the frames `around`.
    fn none(around: &'f HeldFrames, recorded: usize) -> Self {
        Self {
            held: Vec::new(),
            says: false,
            recorded,
            around,
            parameters: Vec::new(),
            replaced: Vec::new(),
            taken: Vec::new(),
            unstated: Vec::new(),
            told: Vec::new(),
            held_at: HashMap::new(),
            left: Vec::new(),
        }
    }

    /// `locals`, assumed where the context stands, for a bound that stands on the frames `around`.
    fn over(
        context: &mut Context,
        locals: &[(Free, Term)],
        around: &'f HeldFrames,
        recorded: usize,
    ) -> Result<Self, Error> {
        let mut hypotheses = Self {
            held: locals.iter().map(|(name, _)| *name).collect(),
            ..Self::none(around, recorded)
        };
        for (name, type_) in locals {
            let type_ = hypotheses.spelled(context, type_)?;
            context.assume(name, &type_);
            hypotheses.parameters.push(Parameter {
                binder: *name,
                type_,
                argument: Term::free_var(name),
                field: None,
            });
        }

        Ok(hypotheses)
    }

    /// These, and each of `said`, held as the scope's own proofs are.
    fn saying(mut self, context: &mut Context, said: &[Stating]) -> Result<Self, Error> {
        self.says = !said.is_empty();
        for Stating {
            binder,
            statement,
            proof,
            field,
        } in said
        {
            let type_ = self.spelled(context, statement)?;
            context.assume(binder, &type_);
            self.parameters.push(Parameter {
                binder: *binder,
                type_,
                argument: proof.clone(),
                field: field.clone(),
            });
            self.held.push(*binder);
        }

        Ok(self)
    }

    /// The function that proves `bound` from `facts`, none of which is in force where the context stands, read as `reading` says; or the refusal of the search over them. `unread` is `None` at the first asking, and at one after it the facts to tell a condition at a time first: where that tells nothing, the bound is asked again for what the scope holds as a proof alone. Of a search told so, or of what the scope's values say of their indices ([`Hypotheses::saying`]), the refusal is as it reads where the bound stands ([`Refusal::told_of`]).
    fn asked(
        mut self,
        context: &mut Context,
        facts: &[Fact],
        bound: &Term,
        reading: Reading,
        unread: Option<&HashSet<Free>>,
    ) -> Result<Result<Term, Left>, Error> {
        for fact in facts {
            self.take(context, fact)?;
        }
        let bound = self.spelled(context, bound)?;
        if reading == Reading::Fields {
            return Ok(match self.by_fields(context, &bound)? {
                Some(proof) => self.applied(context, bound, proof)?.ok_or(Left::Unapplied),
                None => Err(Left::Unasked),
            });
        }
        let mut whole = HashSet::new();
        let told = match unread {
            Some(unread) => self.tell_conditions(context, unread, &mut whole)?,
            None => false,
        };
        if unread.is_some() && !told && reading != Reading::Held {
            return Ok(Err(Left::Unasked));
        }
        // With nothing told, nor said of an index, the search is not asked twice: with no fact of an arm's it is the question that was refused, and past the first asking it is the one before this, which leaves what is held to read.
        let refused_already = !told && !self.says && (facts.is_empty() || unread.is_some());
        let refused = match refused_already {
            true => Err(None),
            false => self.proved(context, &bound)?.map_err(Some),
        };
        let proof = match refused {
            Ok(proof) => proof,
            Err(refusal) => {
                // The first asking is read for which hypotheses it left, by the variables they are.
                let left = refusal.map(|refusal| match !told && !self.says {
                    true => refusal,
                    false => {
                        let conditions = self.conditions_told();
                        let fields = self
                            .parameters
                            .iter()
                            .filter(|parameter| whole.contains(&parameter.binder))
                            .filter_map(|parameter| parameter.field.as_ref())
                            .map(|(_, field)| field)
                            .collect::<Vec<_>>();

                        refusal.told_of(&whole, &fields, conditions, |term| self.applied_to(term))
                    }
                });

                match self.by_rewriting(context, &bound, reading)? {
                    Some(proof) => proof,
                    None => {
                        return Ok(Err(
                            left.map_or(Left::Unasked, |left| Left::Refused(Box::new(left)))
                        ));
                    }
                }
            }
        };

        Ok(self.applied(context, bound, proof)?.ok_or(Left::Unapplied))
    }

    /// A proof of `bound` where the context stands, by the fill, by the search or by a rest that states it, or the refusal of the search where none gives one.
    ///
    /// **A proof put for a variable is no fact.** Where a bound is not asked again, a proof that stands in a term states nothing: it was found for the call that takes it, out of what may be closed to whoever asks, and whoever wants it read names it. So the search is told which variables are put for proofs, and for which: it reads nothing off one, and reads a call that holds one as holding the proof.
    ///
    /// A rest is told the same way: what it states, its conditions do. The whole of it is asked for only by a bound the search reads nothing of, as a step of a check asks for the check of what is left of the list: such a bound is compared with each, and with what is left written out, which is proved here where it is the one.
    fn proved(&self, context: &mut Context, bound: &Term) -> Result<Result<Term, Refusal>, Error> {
        let proofs = self
            .replaced
            .iter()
            .map(|put| (put.binder, put.proof.clone()))
            .chain(
                self.aside()
                    .map(|(told, proof)| (told.binder, proof.clone())),
            )
            .collect();

        let searched = context.with_asking_again(proofs, |context| {
            Ok::<_, Error>(match trivially_inhabited(context, bound)? {
                Trivial::Proof(proof) => Ok(proof),
                Trivial::Reduct(reduced) => match entail_part(context, bound, &reduced)? {
                    Entailed::Proved(proof) => Ok(proof),
                    Entailed::Refused(refusal) => Err(*refusal),
                },
            })
        })?;
        if let Err(refusal) = &searched
            && refusal.unread_hypotheses().is_none()
        {
            for (told, _) in self.aside() {
                if converted(context, &told.statement, bound, bound)? {
                    return Ok(Ok(Term::free_var(&told.binder)));
                }
            }
            for (of, left) in &self.left {
                let decision = match left.holds {
                    true => left.decision.clone(),
                    false => Term::negated(left.decision.clone()),
                };
                let stated = held_as(context, &decision);
                if !converted(context, &stated, bound, bound)? {
                    continue;
                }
                let held = Term::free_var(of);
                let proof = in_its_cases(context, &left.cases, &held, |_| Ok(embed(&held)))?;
                if let Some(proof) = proved_as(context, bound, proof)? {
                    return Ok(Ok(proof));
                }
            }
        }

        Ok(searched)
    }

    /// What each condition told states, which the search reads as a fact, for the report of its refusal to look among ([`Refusal::told`]).
    fn conditions_told(&self) -> ToldConditions {
        let local = |name: &Free| {
            self.parameters
                .iter()
                .find(|parameter| parameter.binder == *name)
                .and_then(Parameter::local)
        };
        let stated = self.told.iter().filter_map(|told| match &told.shown {
            Shown::Past { hypothesis, .. } => Some((local(hypothesis), told.statement.clone())),
            Shown::Proof(_) | Shown::Within { .. } | Shown::Rewritten(_) => None,
        });

        ToldConditions {
            frames: self.around.clone(),
            stated: stated.collect(),
        }
    }

    /// What is told that the search is to read nothing of, each beside its proof, or beside what proves it in the cases it was met in.
    fn aside(&self) -> impl Iterator<Item = (&Told, &Term)> {
        self.told.iter().filter_map(|told| match &told.shown {
            Shown::Proof(proof) | Shown::Within { proof, .. } => Some((told, proof)),
            Shown::Past { .. } | Shown::Rewritten(_) => None,
        })
    }

    /// Assume `fact`, and be handed it by reflexivity. Nothing where it does not elaborate as a statement of its own, as one over a local left out does not.
    fn take(&mut self, context: &mut Context, fact: &Fact) -> Result<(), Error> {
        let scrutinee = self.spelled(context, &fact.scrutinee)?;
        let case = self.spelled(context, &fact.case)?;
        let written = match &*case {
            Subterm::Intrinsic(Intrinsic::Bool(holds)) => {
                case_of(context, embed(&scrutinee), *holds)
            }
            _ => equation(context, &scrutinee, &case),
        };
        if let Some(carrier) = self.hold(context, fact.held, &written)? {
            self.taken.push(Taken {
                scrutinee,
                case,
                carrier,
                held: fact.held,
            });
        }

        Ok(())
    }

    /// Tell each hypothesis of `unread` a condition of which is asked under another ([`leans`]) a condition at a time, as those standing by themselves are read. Whether anything was told, `whole` given each of which everything was.
    fn tell_conditions(
        &mut self,
        context: &mut Context,
        unread: &HashSet<Free>,
        whole: &mut HashSet<Free>,
    ) -> Result<bool, Error> {
        let hypotheses = self
            .parameters
            .iter()
            .filter(|parameter| unread.contains(&parameter.binder))
            .map(|parameter| (parameter.binder, parameter.type_.clone()))
            .collect();

        self.tell_each(context, hypotheses, whole)
    }

    /// Tell each of `hypotheses`, a local and what it states, a condition at a time where one of its conditions is asked under another ([`leans`]). Whether anything was told, `whole` given each of which everything was.
    fn tell_each(
        &mut self,
        context: &mut Context,
        hypotheses: Vec<(Free, Term)>,
        whole: &mut HashSet<Free>,
    ) -> Result<bool, Error> {
        let mut told = false;
        for (held, statement) in hypotheses {
            let Some((decision, holds)) = came_out(context, &statement)? else {
                continue;
            };
            if !leans(context, &decision, holds)? {
                continue;
            }
            let mut found = Vec::new();
            conditions(context, decision, holds, None, &mut Vec::new(), &mut found)?;
            let mut all = true;
            // What came of each, by its place: what a rest joins is told from it, and is not where the rest is not.
            let mut known: Vec<Option<(Free, Term)>> = Vec::with_capacity(found.len());
            for condition in found {
                let rest = condition.rest;
                let of = match condition.of {
                    Some(rest) => known[rest].clone(),
                    None => Some((held, statement.clone())),
                };
                let one = match of {
                    // Nothing is told of what is written out: its conditions are, each by itself.
                    Some((held, _)) if rest == Some(Rest::Written) => {
                        self.left.push((held, condition));
                        known.push(None);
                        continue;
                    }
                    Some((of, statement)) => {
                        self.tell(context, condition, &held, &of, &statement)?
                    }
                    None => None,
                };
                told |= one.is_some() && rest.is_none();
                all &= one.is_some();
                known.push(one);
            }
            if all {
                whole.insert(held);
            }
        }

        Ok(told)
    }

    /// Assume that the decision of `condition` came out as it did, a local of the function's own told of `held`, which holds `statement`: `hypothesis`, or the rest of it that this is a condition of. The local and what it states, or `None` where it is not told: one that states nothing by itself, though each proof in it that rests on its cases is proved from the hypothesis ([`Hypotheses::put_past`]), is left, and so is one that says what the hypothesis does.
    fn tell(
        &mut self,
        context: &mut Context,
        condition: Condition,
        hypothesis: &Free,
        held: &Free,
        statement: &Term,
    ) -> Result<Option<(Free, Term)>, Error> {
        let (told, shown) = match condition.rest {
            Some(_) => {
                let held = Term::free_var(held);
                let Some([told, proof]) = by_itself(context, &condition, &held)? else {
                    return Ok(None);
                };

                (told, Shown::Proof(proof))
            }
            None => {
                let alone = match condition.cases.is_empty() {
                    true => condition.decision.clone(),
                    false => at_proofs(context, &condition.decision, |context, placed| {
                        self.put_past(context, &condition.cases, held, placed)
                    })?,
                };
                let asked = case_of(context, embed(&alone), condition.holds);
                let Some(told) = stated(context, &asked)? else {
                    return Ok(None);
                };
                let past = Shown::Past {
                    hypothesis: *hypothesis,
                    of: *held,
                    condition,
                };

                (zonk_solved_term_metas(context, &told), past)
            }
        };
        if told.hash_up_to_universes() == statement.hash_up_to_universes() {
            return Ok(None);
        }

        let binder = context.fresh(None);
        context.assume(&binder, &told);
        self.told.push(Told {
            binder,
            statement: told.clone(),
            shown,
        });

        Ok(Some((binder, told)))
    }

    /// The variable put for a proof a condition holds, met in `cases` of what `held` holds, at the proposition its place states: one for every condition that holds a proof of it, two proofs of one proposition being one value, and proved past the cases it was first met in where the function names it ([`Shown::Within`]).
    ///
    /// **One that stands in an arm of the condition's own is proved here**, since it may rest on that arm: `None` where it is not proved so, and it stays where it is.
    ///
    /// **A proof that proposition holds is put for its variable first**, as the bound of the outer read of `List/get(xs, List/get(ys, i))` holds the inner one's: a place states its proposition with each proof as it was written, and past the cases that one rests on it states nothing.
    ///
    /// **So it is looked for by its place's proposition as that is written, ahead of all this.** The index of a read stands in the read, and once more in what the read's proof states, so in a read at a read at a read each proof is met twice as often as the one that holds it. And by the proposition, never by the proof: one term may prove many, and any proof of one will do.
    fn put_past(
        &mut self,
        context: &mut Context,
        cases: &[(Term, bool)],
        held: &Free,
        placed: &PartAtType,
    ) -> Result<Option<Term>, Error> {
        if let Some(binder) = self.held_at.get(placed.type_) {
            return Ok(Some(Term::free_var(binder)));
        }
        let type_ = recurse(|| {
            at_proofs(context, placed.type_, |context, placed| {
                self.put_past(context, cases, held, placed)
            })
        })?;
        let met = self
            .aside()
            .find(|(told, _)| told.statement == type_)
            .map(|(told, _)| told.binder);
        if let Some(binder) = met {
            self.held_at.insert(placed.type_.clone(), binder);
            return Ok(Some(Term::free_var(&binder)));
        }
        let shown = match placed.in_arm {
            true => {
                let held = Term::free_var(held);
                let Some(proof) = proved_past(context, cases, &held, placed.part, &type_)? else {
                    return Ok(None);
                };

                Shown::Proof(proof)
            }
            false => Shown::Within {
                of: *held,
                cases: cases.to_vec(),
                proof: placed.part.clone(),
            },
        };

        let binder = context.fresh(None);
        context.assume(&binder, &type_);
        self.held_at.insert(placed.type_.clone(), binder);
        self.told.push(Told {
            binder,
            statement: type_,
            shown,
        });

        Ok(Some(Term::free_var(&binder)))
    }

    /// Assume the statement `written`, an equation both of whose sides are one where the bound stands, as `binder`: the type its sides are of, or `None` where it does not elaborate.
    fn hold(
        &mut self,
        context: &mut Context,
        binder: Free,
        written: &Lowered,
    ) -> Result<Option<Term>, Error> {
        let Some(type_) = stated(context, written)? else {
            return Ok(None);
        };
        let type_ = zonk_solved_term_metas(context, &type_);
        let reduced = reduce_with(context, &type_)?;
        let family = Global::Authored(context.syntax().equality.family.authored());
        let [carrier, ..] = equation_of(family, &reduced).expect("a fact is stated by an equation");
        let carrier = carrier.clone();
        let argument = self.applied_to(&reflexivity_of(context, &reduced));

        self.assume(context, binder, type_, argument);

        Ok(Some(carrier))
    }

    /// A proof of `bound` from the facts rewritten by one another, or `None` where none stands in another nor in the bound, or the search refuses it so. Where it does and `reading` is no [`Reading::Whole`], the bound is asked once more with what the facts say of the parts of their values ([`Hypotheses::take_apart`]), which rewrites a name in the bound that a hypothesis is still written over.
    fn by_rewriting(
        &mut self,
        context: &mut Context,
        bound: &Term,
        reading: Reading,
    ) -> Result<Option<Term>, Error> {
        let (mut equations, mut facts) = self.equations(context)?;
        // What a part says is no word of the fact it is part of, nor a condition of the one it was told of, so each is a fact of its own to the equations. A rest says nothing that its conditions do not, and is left out.
        let mut next = equations.len();
        let conditions = self
            .told
            .iter()
            .filter(|told| matches!(told.shown, Shown::Past { .. }));
        for told in conditions {
            facts.push(Stated {
                of: next,
                statement: told.statement.clone(),
                proof: Term::free_var(&told.binder),
                left: REWRITES,
                apart: false,
            });
            next += 1;
        }
        // What the facts say as their arms do. One rewritten may have lost a side by it: two that name one value come to say that their names are one, and no more what the value is.
        let mut stated = facts.clone();
        if let Some(proof) = self.rewrite(context, &mut equations, &mut facts, bound)? {
            return Ok(Some(proof));
        }
        if let Some(proof) = self.proved_once_rewritten(context, &equations, &facts, bound)? {
            return Ok(Some(proof));
        }

        if reading == Reading::Whole {
            return Ok(None);
        }

        // Those of what the arms say first, which the rest is rewritten by before its own are read: a part so known needs no proof carried from one fact to another.
        let mut taken = self.take_apart(context, &mut equations, &mut stated, &mut next)?;
        if taken.is_empty() {
            taken = self.take_apart(context, &mut equations, &mut facts, &mut next)?;
        }
        if !taken.is_empty() {
            if let Some(proof) =
                self.read_parts(context, &mut equations, &mut facts, &mut next, taken, bound)?
            {
                return Ok(Some(proof));
            }
            if let Some(proof) = self.proved_once_rewritten(context, &equations, &facts, bound)? {
                return Ok(Some(proof));
            }
        }
        if let Some(proof) = self.by_the_whole(context, bound)? {
            return Ok(Some(proof));
        }

        if reading != Reading::Held
            || !self.take_held(context, &mut equations, &mut facts, &mut next)?
        {
            return self.proved_once_told(context, &equations, &facts, bound);
        }
        if let Some(proof) = self.rewrite(context, &mut equations, &mut facts, bound)? {
            return Ok(Some(proof));
        }
        let taken = self.take_apart(context, &mut equations, &mut facts, &mut next)?;
        if let Some(proof) =
            self.read_parts(context, &mut equations, &mut facts, &mut next, taken, bound)?
        {
            return Ok(Some(proof));
        }
        if let Some(proof) = self.proved_once_rewritten(context, &equations, &facts, bound)? {
            return Ok(Some(proof));
        }

        if let Some(proof) = self.by_the_whole(context, bound)? {
            return Ok(Some(proof));
        }

        self.proved_once_told(context, &equations, &facts, bound)
    }

    /// Add `taken`, parts of values `facts` equate, to them, each rewritten by the rest and the rest by it, and so on with the parts of what that comes to. A proof of `bound` where [`Hypotheses::rewrite`] ends at one.
    fn read_parts(
        &mut self,
        context: &mut Context,
        equations: &mut Vec<Equation>,
        facts: &mut Vec<Stated>,
        next: &mut usize,
        mut taken: Vec<Stated>,
        bound: &Term,
    ) -> Result<Option<Term>, Error> {
        while !taken.is_empty() {
            facts.append(&mut taken);
            if let Some(proof) = self.rewrite(context, equations, facts, bound)? {
                return Ok(Some(proof));
            }
            taken = self.take_apart(context, equations, facts, next)?;
        }

        Ok(None)
    }

    /// Add what the scope holds as a proof to `facts`, and say whether an equation is among it: each equation, told to `equations`, and each other proposition that one of those replaces a term of. An equation is brought to its form and so is whatever names what it replaces: under `g(x) = g(y)` a claim `F(g(x))` may stand as it is, and it is the fact `F(g(y))` that has to move.
    fn take_held(
        &mut self,
        context: &mut Context,
        equations: &mut Vec<Equation>,
        facts: &mut Vec<Stated>,
        next: &mut usize,
    ) -> Result<bool, Error> {
        let mut others = Vec::new();
        let mut any = false;
        let held = self
            .parameters
            .iter()
            .filter(|known| self.held.contains(&known.binder))
            .map(|known| (known.binder, known.type_.clone()))
            .collect::<Vec<_>>();
        for (binder, statement) in held {
            let fact = Stated {
                of: *next,
                statement,
                proof: Term::free_var(&binder),
                left: REWRITES,
                apart: false,
            };
            *next += 1;
            if fact.equates_values(context)? {
                tells(context, equations, &fact)?;
                if let Some(denied) = given_false(context, &fact)? {
                    tells(context, equations, &denied)?;
                    facts.push(denied);
                }
                facts.push(fact);
                any = true;
            } else if is_prop(context, &fact.statement)? {
                others.push(fact);
            }
        }
        facts.extend(others.into_iter().filter(|fact| {
            equations
                .iter()
                .any(|equation| holds(&fact.statement, &equation.side))
        }));

        Ok(any)
    }

    /// Each of `facts` rewritten by the others' `equations`, behind those its own leads to ([`settled_first`]). What a fact is rewritten to is an equation as well, so they are read again until none says anything new: whichever of two a third is rewritten by first, the other is met in what it came to. One taken apart is left as it is: it is no equation, its side being a value, and what it says its parts do.
    ///
    /// It ends at a proof of `bound` where a fact comes to put a variable in its own value, which refutes the facts. Rewritten by it, the others would hold that value in itself once more with each rewrite they have left.
    fn rewrite(
        &mut self,
        context: &mut Context,
        equations: &mut Vec<Equation>,
        facts: &mut [Stated],
        bound: &Term,
    ) -> Result<Option<Term>, Error> {
        for fact in facts.iter().filter(|fact| !fact.apart) {
            if let Some(proof) = fact.coming_round(context, bound)? {
                return Ok(Some(proof));
            }
        }
        let settled = settled_first(context, equations)?;
        facts.sort_by_cached_key(|fact| {
            settled
                .iter()
                .position(|of| *of == fact.of)
                .unwrap_or(settled.len())
        });
        let mut told = true;
        while mem::take(&mut told) {
            for fact in facts.iter_mut().filter(|fact| !fact.apart) {
                let (statement, made) = rewritten(
                    context,
                    equations,
                    Some(fact.of),
                    &fact.statement,
                    Carried::Onward,
                    &mut fact.left,
                )?;
                if made.is_empty() {
                    continue;
                }
                let proof = made.iter().fold(fact.proof.clone(), |proof, rewrite| {
                    rewrite.carried(equations, proof)
                });
                let binder = context.fresh(None);
                context.assume(&binder, &statement);
                fact.proof = Term::free_var(&binder);
                fact.statement = statement.clone();
                self.told.push(Told {
                    binder,
                    statement,
                    shown: Shown::Rewritten(proof),
                });
                if let Some(proof) = fact.coming_round(context, bound)? {
                    return Ok(Some(proof));
                }
                told |= tells(context, equations, fact)?;
            }
        }

        Ok(None)
    }

    /// Whether a fact rewritten says anything. One that comes to hold of itself tells the search nothing it was not told: `i < n` does, rewritten by the same guard under the other of its two spellings, and so does a condition an arm states already.
    fn says_anew(&self, context: &mut Context) -> Result<bool, Error> {
        for told in &self.told {
            if matches!(told.shown, Shown::Rewritten(_))
                && matches!(
                    trivially_inhabited(context, &told.statement)?,
                    Trivial::Reduct(_)
                )
            {
                return Ok(true);
            }
        }

        Ok(false)
    }

    /// A proof of `bound`, rewritten by `equations`, from what stands assumed, or from one of `facts` that equates two values of different cases.
    fn proved_once_rewritten(
        &self,
        context: &mut Context,
        equations: &[Equation],
        facts: &[Stated],
        bound: &Term,
    ) -> Result<Option<Term>, Error> {
        let mut left = REWRITES;
        let (asked, made) = rewritten(context, equations, None, bound, Carried::Back, &mut left)?;
        if (!made.is_empty() || self.says_anew(context)?)
            && let Ok(proof) = self.proved(context, &asked)?
        {
            return Ok(Some(
                made.iter()
                    .rev()
                    .fold(proof, |proof, rewrite| rewrite.carried(equations, proof)),
            ));
        }
        for fact in facts {
            if let Some(proof) = fact.refuting(context, bound)? {
                return Ok(Some(proof));
            }
        }

        Ok(None)
    }

    /// A proof of `bound` where the context stands, by a function of the fields of each value the parameters read a field off, handed the fields and the parameters. `None` where they read none, or where what they say over the fields does not refute itself.
    fn by_fields(&self, context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
        // A field may be read in what a call computes to alone, as `first(s)` reads one that is `s.t`.
        let mut said = Vec::new();
        for parameter in &self.parameters {
            let computed = unfoldings(context, &parameter.type_)?;
            said.extend(computed.into_iter().map(|(_, computed)| computed));
            said.push(parameter.type_.clone());
        }
        let opened = read_off(said);
        if opened.is_empty() {
            return Ok(None);
        }
        let calls = opened
            .iter()
            .filter(|value| !matches!(&***value, Subterm::Var(_) | Subterm::Proj(_)))
            .cloned()
            .collect::<Vec<_>>();
        let opened = opened.into_iter().collect::<HashSet<_>>();

        context.with_frame(|context| {
            let mut inside = Self::none(self.around, self.recorded);
            // What each term of the parameters is inside, whole values ahead of what stands in them.
            let mut inner = HashMap::new();
            for parameter in &self.parameters {
                for call in &calls {
                    if inner.contains_key(call) || !stands_in(&parameter.type_, call) {
                        continue;
                    }
                    let typed =
                        synth_neutral(context, &Binders::default(), &Opened::default(), call)
                            .probed()
                            .map_err(|refusal| Error::reduce_exhausted(call.clone(), refusal))?;
                    // One no type is read off stays as it is written, and nothing is said of its fields.
                    if let Some(Some(type_)) = typed {
                        let type_ = put_for(&inner, &type_);
                        inside.read_as_fields(context, call.clone(), type_, &opened, &mut inner)?;
                    }
                }
                let value = Term::free_var(&parameter.binder);
                let type_ = put_for(&inner, &parameter.type_);
                inside.read_as_fields(context, value, type_, &opened, &mut inner)?;
            }
            let bound = put_for(&inner, bound);
            let proof = inside.by_rewriting(context, &bound, Reading::Held)?;

            Ok(match proof {
                Some(proof) => inside.applied(context, bound, proof)?,
                None => None,
            })
        })
    }

    /// What a function of these parameters proves of `bound` over a name for each expression a call standing in them cannot be opened at, `facts` taken first as [`Hypotheses::asked`] takes them. `unread` is what a condition at a time is told of, as it is there.
    ///
    /// **A call that computes to a term as it stands is given no name**, so a claim every call of which does is asked nothing more.
    fn by_names(
        mut self,
        context: &mut Context,
        facts: &[Fact],
        bound: &Term,
        unread: &HashSet<Free>,
    ) -> Result<Naming, Error> {
        for fact in facts {
            self.take(context, fact)?;
        }
        let bound = self.spelled(context, bound)?;

        // The innermost first: a name for what one is opened at opens those that hold it too.
        let mut sizes = HashMap::new();
        let mut standing = iter::once(&bound)
            .chain(self.parameters.iter().map(|parameter| &parameter.type_))
            .flat_map(calls)
            .collect::<Vec<_>>();
        standing.sort_by_cached_key(|call| size(call, &mut sizes));
        let mut naming = Naming::default();
        let mut asked = HashSet::new();
        let mut names = Vec::<Expression>::new();
        for call in standing {
            if !asked.insert(call.hash_up_to_universes()) {
                continue;
            }
            // Each on an allowance of its own, so that one long to compute hides no other.
            let stopped = context
                .within_first_allowance(&call, |context| self.stopped_at(context, &call, &names))?;
            match stopped {
                Some(Some(Unopened::At(at))) if naming.call.is_none() => {
                    naming.call = Some([&call, &at].map(|term| self.applied_to(term)));
                }
                Some(Some(Unopened::Over(named))) => {
                    for expression in named {
                        if !names.iter().any(|known| known.is(&expression)) {
                            names.push(expression);
                        }
                    }
                }
                Some(Some(Unopened::At(_)) | None) => {}
                None => naming.ran_out = true,
            }
        }
        if names.is_empty() {
            return Ok(naming);
        }

        let asked = self.with_names(context, &names, |context, mut inside, put| {
            inside.says = true;

            inside.asked(context, &[], &put.put(&bound), Reading::Held, Some(unread))
        })?;
        match asked {
            Ok(proof) => {
                naming.proof = self.applied(context, bound, proof)?;
                naming.unapplied = naming.proof.is_none();
            }
            Err(Left::Unapplied) => naming.unapplied = true,
            Err(Left::Refused(_) | Left::Unasked) => {}
        }

        Ok(naming)
    }

    /// Why `call` cannot be opened as it stands, where what it computes to is no term: `None` where it is one, where the call computes to nothing else, and where it opens over the names `known`.
    ///
    /// **What it computes to is a term wherever no match stands in it.** Each part is then typed by what is put for the parameters it names, and only an arm types a part by more than that.
    ///
    /// **A call that is no term where the function stands is given no name.** One in an arm of the statement's own may rest on that arm's case, as `10 / x > 1` does where `x != 0` is `true`. What is proved over a name is handed what the name stands for, and that may be no term there either.
    ///
    /// An expression is named only where the call is still not opened with the others named, so that what is proved is said over as few names as it takes.
    fn stopped_at(
        &self,
        context: &mut Context,
        call: &Term,
        known: &[Expression],
    ) -> Result<Option<Unopened>, Error> {
        let expressions = expressions_of(context, call)?;
        if expressions.is_empty() {
            return Ok(None);
        }
        let Some(opened) = unfolding(context, call)? else {
            return Ok(None);
        };
        if !holds_a_match(&opened)
            || elaborates(context, &embed(&opened))?
            || !elaborates(context, &embed(call))?
        {
            return Ok(None);
        }
        if !known.is_empty() && self.opens_over(context, call, known)? {
            return Ok(None);
        }
        if !self.opens_over(context, call, &expressions)? {
            // One that names a local, where one does: a reader takes no number for a parameter.
            let at = expressions
                .iter()
                .find(|expression| expression.term.has_local_free())
                .unwrap_or(&expressions[0]);

            return Ok(Some(Unopened::At(at.term.clone())));
        }
        let mut named = expressions;
        let mut place = 0;
        while named.len() > 1 && place < named.len() {
            let mut fewer = named.clone();
            fewer.remove(place);
            match self.opens_over(context, call, &fewer)? {
                true => named = fewer,
                false => place += 1,
            }
        }

        Ok(Some(Unopened::Over(named)))
    }

    /// What `ask` answers of the function [`Hypotheses::over_names`] makes for `expressions`, asked with nothing else in scope: a parameter keeps its name there at another type, and what was read of it at this one's is no answer.
    fn with_names<R>(
        &self,
        context: &mut Context,
        expressions: &[Expression],
        ask: impl FnOnce(&mut Context, Self, Named) -> Result<R, Error>,
    ) -> Result<R, Error> {
        profile!("entailment::with_names");
        context.standing_on_nothing(|context| {
            context.with_frame(|context| {
                let (inside, put) = self.over_names(context, expressions)?;

                ask(context, inside, put)
            })
        })
    }

    /// Whether what `call` computes to is a term once each of `expressions` is a name.
    fn opens_over(
        &self,
        context: &mut Context,
        call: &Term,
        expressions: &[Expression],
    ) -> Result<bool, Error> {
        self.with_names(context, expressions, |context, _, put| {
            let call = put.put(call);
            let opened = unfolding(context, &call)?.unwrap_or(call);

            elaborates(context, &embed(&opened))
        })
    }

    /// A function handed what this one is and a name for each of `expressions`, with the equation that says what it is, assumed where the context stands: a name ahead of the first parameter whose type holds its expression, which names what the expression does and so stands after it, and last where none does.
    fn over_names(
        &self,
        context: &mut Context,
        expressions: &[Expression],
    ) -> Result<(Self, Named), Error> {
        let mut inside = Self::none(self.around, self.recorded);
        let mut put = Named::default();
        let mut left = expressions.iter().collect::<Vec<_>>();
        for parameter in &self.parameters {
            let (ahead, behind) = left
                .into_iter()
                .partition::<Vec<_>, _>(|named| stands_in(&parameter.type_, &named.term));
            left = behind;
            for expression in ahead {
                inside.name(context, &mut put, expression)?;
            }
            let binder = parameter.binder;
            inside.assume(
                context,
                binder,
                put.put(&parameter.type_),
                Term::free_var(&binder),
            );
            inside.held.push(binder);
        }
        for expression in left {
            inside.name(context, &mut put, expression)?;
        }

        Ok((inside, put))
    }

    /// Take a name for `expression`, and the equation that says it is that, `put` holding the names taken so far.
    fn name(
        &mut self,
        context: &mut Context,
        put: &mut Named,
        expression: &Expression,
    ) -> Result<(), Error> {
        let Expression { term, type_ } = expression;
        let name = context.fresh(None);
        let said = put.put(term);
        self.assume(context, name, put.put(type_), term.clone());
        self.held.push(name);

        let written = equation(context, &Term::free_var(&name), &said);
        let equal = context.fresh(None);
        if self.hold(context, equal, &written)?.is_some() {
            self.held.push(equal);
        }
        put.names
            .insert(term.hash_up_to_universes(), Term::free_var(&name));

        Ok(())
    }

    /// `value`, of type `type_`, as this function takes it: the literal of its fields where it is among `opened` and of a structure or a tuple, each read off it and taken so in turn, and otherwise a variable handed it. A proposition's proof is one, and stays whole, as does a value whose fields are closed to the declaration under way.
    ///
    /// One no field is read off stays whole too: a fact that puts it in its own value names it as it is, and a structure holds any number of fields that nothing reads.
    ///
    /// **Each read is told apart in `inner`, the value's own and every field's beneath it.** So a fact of one field names that field's variable alone. Over the literal it would name every field, each equation of another would rewrite it, and facts of n fields would cost the cube of n.
    fn read_as_fields(
        &mut self,
        context: &mut Context,
        value: Term,
        type_: Term,
        opened: &HashSet<Term>,
        inner: &mut HashMap<Term, Term>,
    ) -> Result<Term, Error> {
        let layout = match !opened.contains(&value) || is_prop(context, &type_)? {
            true => Layout::Whole,
            false => {
                let reduced = reduce_with(context, &type_)?;

                layout(context, &reduced)?
            }
        };
        let Layout::Fields(telescope, structure) = layout else {
            let binder = context.fresh(None);
            self.assume(context, binder, type_, value.clone());
            self.held.push(binder);
            let name = Term::free_var(&binder);
            inner.insert(value, name.clone());

            return Ok(name);
        };
        let mut fields = Vec::with_capacity(telescope.len());
        let mut cursor = telescope.cursor();
        while let Some(Entry { domain, .. }) = cursor.entry() {
            let field = field_read(value.clone(), structure.as_ref(), fields.len());
            let field = recurse(|| self.read_as_fields(context, field, domain, opened, inner))?;
            cursor.advance(field.clone());
            fields.push(field);
        }
        let literal = literal_of(structure, fields);
        inner.insert(value, literal.clone());

        Ok(literal)
    }

    /// Take apart each of `facts` whose two sides are built alike ([`Stated::parts`]), once each: its parts, facts of their own, told to `equations` and numbered from `next`. A part whose type names another part is no equation where the two are of two types, two proofs are one value and make none worth stating, and one nothing proves is no fact.
    ///
    /// **Each keeps the rewrites its fact has left, and spends none by being taken.** A part is smaller than the values it is of, and no value goes on without end once it is computed, so only a rewrite can lead back to a value taken apart before: one built of itself through another fact is taken apart as often as it is rewritten to it. So a run is read to the end of what both sides write, however long.
    fn take_apart(
        &mut self,
        context: &mut Context,
        equations: &mut Vec<Equation>,
        facts: &mut [Stated],
        next: &mut usize,
    ) -> Result<Vec<Stated>, Error> {
        let mut taken = Vec::new();
        for fact in facts.iter_mut().filter(|fact| !fact.apart) {
            let parts = fact.parts(context)?;
            fact.apart = !parts.is_empty();
            let mut unstated = false;
            for part in parts {
                let Some(statement) = stated(context, &equation(context, &part.name, &part.part))?
                else {
                    unstated = true;
                    continue;
                };
                let statement = zonk_solved_term_metas(context, &statement);
                if equates_proofs(context, &statement)? {
                    continue;
                }
                // A match on the fact writes both its values again, a run's for each element. Those are of one type, so the function that reads one serves them all.
                let solved = match part.elements {
                    Some(_) => None,
                    None => solved_part(context, fact, &statement)?,
                };
                let proof = match solved {
                    Some(proof) => proof,
                    None => match read_part(context, fact, &statement, &part)? {
                        Some(proof) => proof,
                        None => continue,
                    },
                };
                let proof = zonk_solved_term_metas(context, &proof);
                let binder = context.fresh(None);
                context.assume(&binder, &statement);
                self.told.push(Told {
                    binder,
                    statement: statement.clone(),
                    shown: Shown::Rewritten(proof),
                });
                let told = Stated {
                    of: *next,
                    statement,
                    proof: Term::free_var(&binder),
                    left: fact.left,
                    apart: false,
                };
                *next += 1;
                tells(context, equations, &told)?;
                taken.push(told);
            }
            if unstated {
                self.unstated.push(fact.clone());
            }
        }

        Ok(taken)
    }

    /// A proof of `bound` by the match on a fact a part of which no equation states: it solves the types and the parts together ([`solved_part`]). Each is asked once.
    fn by_the_whole(&mut self, context: &mut Context, bound: &Term) -> Result<Option<Term>, Error> {
        for fact in mem::take(&mut self.unstated) {
            if let Some(proof) = solved_part(context, &fact, bound)? {
                return Ok(Some(proof));
            }
        }

        Ok(None)
    }

    /// A proof of `bound` once each of `facts` that was rewritten is told a condition at a time, as a hypothesis is as it is written ([`Hypotheses::tell_conditions`]): `fits(w)` joins nothing, and `fits(some(x))`, which it comes to where `w` is `some(x)`, joins what a match on that does. `None` where nothing is told so.
    fn proved_once_told(
        &mut self,
        context: &mut Context,
        equations: &[Equation],
        facts: &[Stated],
        bound: &Term,
    ) -> Result<Option<Term>, Error> {
        let rewritten = self
            .told
            .iter()
            .filter(|told| matches!(told.shown, Shown::Rewritten(_)))
            .filter(|told| {
                facts
                    .iter()
                    .any(|fact| fact.proof == Term::free_var(&told.binder))
            })
            .map(|told| (told.binder, told.statement.clone()))
            .collect();
        if !self.tell_each(context, rewritten, &mut HashSet::new())? {
            return Ok(None);
        }

        self.proved_once_rewritten(context, equations, facts, bound)
    }

    /// The equation each fact taken is, as its arm records it, and the statements to rewrite: the hypothesis, and for a test that failed, which is taken as its negation, the equation it is held again as.
    fn equations(&mut self, context: &mut Context) -> Result<(Vec<Equation>, Vec<Stated>), Error> {
        let (mut equations, mut facts) = (Vec::new(), Vec::new());
        for Taken {
            scrutinee,
            case,
            carrier,
            held,
        } in mem::take(&mut self.taken)
        {
            let of = equations.len();
            let failed = matches!(&*case, Subterm::Intrinsic(Intrinsic::Bool(false)));
            let equal = match failed {
                true => context.fresh(None),
                false => held,
            };
            if failed {
                let written = equation(context, &scrutinee, &case);
                if self.hold(context, equal, &written)?.is_none() {
                    continue;
                }
            }
            facts.extend(
                self.parameters
                    .iter()
                    .filter(|known| known.binder == held || known.binder == equal)
                    .map(|known| Stated {
                        of,
                        statement: known.type_.clone(),
                        proof: Term::free_var(&known.binder),
                        left: REWRITES,
                        apart: false,
                    }),
            );
            equations.push(Equation {
                of,
                carrier,
                computed: reduce_with(context, &scrutinee)?,
                side: scrutinee,
                case,
                proof: Term::free_var(&equal),
            });
        }

        Ok((equations, facts))
    }

    /// `term` with each proof it holds put for a variable at the proposition its place states, the ones that proposition holds before it ([`Hypotheses::put`]). One whose proposition names a binder of `term`'s is at none a parameter could state, and stays.
    fn spelled(&mut self, context: &mut Context, term: &Term) -> Result<Term, Error> {
        at_proofs(context, term, |context, placed| self.put(context, placed))
    }

    /// The variable put for a proof at the proposition its place states, one variable for the two wherever they are met. `None` where the proof stands in an arm of the term's own and is none where the bound stands, which is where the function would be handed it.
    fn put(&mut self, context: &mut Context, placed: &PartAtType) -> Result<Option<Term>, Error> {
        let PartAtType {
            part,
            type_,
            in_arm,
        } = *placed;
        let met = self
            .replaced
            .iter()
            .find(|put| put.proof == *part && put.type_ == *type_);
        if let Some(put) = met {
            return Ok(Some(Term::free_var(&put.binder)));
        }
        let handed_over = !in_arm
            || context
                .standing_alone_on(self.around, |context| is_proof_of(context, part, type_))?;
        if !handed_over {
            return Ok(None);
        }

        let stated = recurse(|| self.spelled(context, type_))?;
        let binder = context.fresh(None);
        self.assume(context, binder, stated, part.clone());
        self.replaced.push(Replaced {
            proof: part.clone(),
            type_: type_.clone(),
            binder,
        });

        Ok(Some(Term::free_var(&binder)))
    }

    fn assume(&mut self, context: &mut Context, binder: Free, type_: Term, argument: Term) {
        context.assume(&binder, &type_);
        self.parameters.push(Parameter {
            binder,
            type_,
            argument,
            field: None,
        });
    }

    /// `term`, over the function's parameters and what is told from them, as it reads where the bound stands and the function is applied. A term a refusal names holds a proof that was put for a variable and no condition, whose local proofs alone name. One a condition holds reads as the condition was written with it: a report asks whether the bound its place states is proved, and never by what.
    fn applied_to(&self, term: &Term) -> Term {
        // The last told first, each being proved from those before it.
        let term = self
            .told
            .iter()
            .rev()
            .fold(term.clone(), |term, told| match &told.shown {
                Shown::Proof(proof) | Shown::Within { proof, .. }
                    if term.mentions_free(&told.binder) =>
                {
                    term.substitute(&[(told.binder, proof.clone())])
                }
                Shown::Proof(_)
                | Shown::Within { .. }
                | Shown::Past { .. }
                | Shown::Rewritten(_) => term,
            });
        let arguments = self
            .parameters
            .iter()
            .map(|parameter| (parameter.binder, parameter.argument.clone()))
            .collect::<Vec<_>>();

        term.substitute(&arguments)
    }

    /// `proof` of `bound` as a function of the parameters it names, applied to what each is where the bound stands: `None` where it names a member of the recursion being elaborated, or does not check as a function. The result is bound at the type the bound is asked at, so what the function answers is spelled as its place is.
    ///
    /// **A condition told is proved here, where the body names it** ([`Shown::Past`]), and so is a proof one holds ([`Shown::Within`]). The function is refused where such a proof does not check.
    ///
    /// The function is checked here, where no arm stands, and its arguments are not, a proof being one where it was put for a variable ([`Hypotheses::put`]): a fact's reflexivity is answered by the equation as it is written, and conversion here answers a sum by an outer arm's equation before it looks the sum up as written.
    fn applied(
        self,
        context: &mut Context,
        bound: Term,
        proof: Term,
    ) -> Result<Option<Term>, Error> {
        let proof = zonk_solved_term_metas(context, &proof);
        let ended = context.fresh(None);
        let mut body = Term::let_(&ended, bound.clone(), proof, Term::free_var(&ended));
        // The last told first, so that what the proof of one names of those before it is written too.
        for told in self.told.into_iter().rev() {
            if !body.mentions_free(&told.binder) {
                continue;
            }
            let proof = match told.shown {
                Shown::Proof(proof) | Shown::Rewritten(proof) => proof,
                Shown::Within { of, cases, proof } => {
                    let held = Term::free_var(&of);
                    let proof = proved_past(context, &cases, &held, &proof, &told.statement)?;
                    let Some(proof) = proof else {
                        return Ok(None);
                    };

                    proof
                }
                Shown::Past { of, condition, .. } => {
                    let proof = shown_past(context, &condition, &Term::free_var(&of))?;
                    let Some(proof) = proved_as(context, &told.statement, proof)? else {
                        return Ok(None);
                    };

                    zonk_solved_term_metas(context, &proof)
                }
            };
            body = Term::let_(&told.binder, told.statement, proof, body);
        }

        let outer = led_round(&self.parameters);
        // Of the parameters, those the body names, and those their types do, but for the locals no function takes.
        let mut named = body.mentions().locals().copied().collect::<HashSet<_>>();
        let mut kept = Vec::new();
        for parameter in self.parameters.into_iter().rev() {
            let stays =
                outer.contains(&parameter.binder) && parameter.local() == Some(parameter.binder);
            if !stays && named.contains(&parameter.binder) {
                named.extend(parameter.type_.mentions().locals().copied());
                kept.push(parameter);
            }
        }
        kept.reverse();

        let function = Term::func(
            kept.iter()
                .map(|parameter| (parameter.binder, parameter.type_.clone())),
            body,
        );

        if names_a_member(context, &function) {
            return Ok(None);
        }
        context.truncate_checked(self.recorded);
        let function = match judged(context, &embed(&function), Mode::Infer)? {
            Ok(function) => zonk_solved_term_metas(context, &function),
            Err(checked) => {
                // Whether each statement the function rests on says anything with no arm in force is a question, and no is an answer: `P(need(w, v))`, whose argument an arm's equation types, says nothing here. Where each does, the function is this module's mistake.
                for statement in kept
                    .iter()
                    .map(|parameter| &parameter.type_)
                    .chain([&bound])
                {
                    if !elaborates(context, &embed(statement))? {
                        return Ok(None);
                    }
                }
                context.note_unchecked(checked);

                return Ok(None);
            }
        };

        Ok(Some(Term::apply(
            function,
            kept.into_iter().map(|parameter| parameter.argument),
        )))
    }
}

/// What no function may take of `parameters`: each whose type names itself or one behind it, which no telescope states, and all that the type of one of those names. A local among them stays the scope's own, named in the function as it is around it.
///
/// A type comes to that where an arm solves a variable it names to a term over the value: that of `x: {n: Nat, ok: Holds(n < i)}` once `i` is `x.n + k`.
fn led_round(parameters: &[Parameter]) -> HashSet<Free> {
    let mut behind = parameters
        .iter()
        .map(|parameter| parameter.binder)
        .collect::<HashSet<_>>();
    let mut pending = Vec::new();
    for parameter in parameters {
        if parameter
            .type_
            .mentions()
            .locals()
            .any(|name| behind.contains(name))
        {
            pending.push(parameter.binder);
        }
        behind.remove(&parameter.binder);
    }
    let mut led = HashSet::new();
    while let Some(name) = pending.pop() {
        if !led.insert(name) {
            continue;
        }
        if let Some(parameter) = parameters.iter().find(|known| known.binder == name) {
            pending.extend(parameter.type_.mentions().locals().copied());
        }
    }

    led
}

/// Join to `found` what `decision` came out as `holds` by: each condition of the matches it is ([`one_arm`]), in the order they are asked, and what the arm it came to answers, `of` being the rest it is found in and `cases` the ones it stands in there already. One that is no such match is all there is.
///
/// **A call that joins more and stands by itself is found as a rest, and what it joins in no case but its own** ([`stands`]): proved past every condition before it, the last of `n` steps would be read through all of them, each at what the whole fact comes to there. One whose proof does not check is not told, and takes with it what it joins.
///
/// **What is written out is found as what is left, with nothing asked of it**, and what it joins stays in the cases before it: whether it stands by itself is read off the whole of it, at each of its conditions.
///
/// A definition is opened by its heads, each a step reduction charges, so one that opens to itself ends as the search's own reading of it does.
fn conditions(
    context: &mut Context,
    decision: Term,
    holds: bool,
    of: Option<usize>,
    cases: &mut Vec<(Term, bool)>,
    found: &mut Vec<Condition>,
) -> Result<(), Error> {
    let Some(OneArm {
        condition,
        taken,
        arm,
    }) = one_arm(context, &decision, holds)?
    else {
        found.push(Condition {
            decision,
            holds,
            of,
            cases: cases.clone(),
            rest: None,
        });
        return Ok(());
    };
    let rest = match arm.is_some() && !cases.is_empty() {
        false => None,
        true if matches!(&*decision, Subterm::Match(_)) => Some(Rest::Written),
        true => stands(context, &decision)?.then_some(Rest::Called),
    };
    if rest.is_some() {
        found.push(Condition {
            decision,
            holds,
            of,
            cases: cases.clone(),
            rest,
        });
    }
    let mut own = Vec::new();
    let (of, cases) = match rest {
        Some(Rest::Called) => (Some(found.len() - 1), &mut own),
        Some(Rest::Written) | None => (of, cases),
    };
    recurse(|| conditions(context, condition.clone(), taken, of, cases, found))?;
    if let Some(arm) = arm {
        cases.push((condition, taken));
        recurse(|| conditions(context, arm, holds, of, cases, found))?;
        cases.pop();
    }

    Ok(())
}

/// What `condition`, a rest that stands by itself ([`stands`]), states, and the proof of it from `held`, a proof of the fact it is a rest of. `None` where it states nothing so.
fn by_itself(
    context: &mut Context,
    condition: &Condition,
    held: &Term,
) -> Result<Option<[Term; 2]>, Error> {
    let written = case_of(context, embed(&condition.decision), condition.holds);
    let Some(told) = stated(context, &written)? else {
        return Ok(None);
    };
    let told = zonk_solved_term_metas(context, &told);

    let proof = shown_past(context, condition, held)?;
    let Some(proof) = proved_as(context, &told, proof)? else {
        return Ok(None);
    };
    let proof = zonk_solved_term_metas(context, &proof);

    Ok(Some([told, proof]))
}

/// `proof`, which stands in `cases` of what `held` proves, as a proof of `statement` where none of them does, or `None` where it is none.
fn proved_past(
    context: &mut Context,
    cases: &[(Term, bool)],
    held: &Term,
    proof: &Term,
    statement: &Term,
) -> Result<Option<Term>, Error> {
    let proof = in_its_cases(context, cases, held, |_| Ok(embed(proof)))?;
    let proof = proved_as(context, statement, proof)?;

    Ok(proof.map(|proof| zonk_solved_term_metas(context, &proof)))
}

/// A proof of what `condition` states, from `held`, a proof of the fact it is a condition of, past the cases it stands in. Stated there as its decision came out, with the proofs it was met with, by which the match on it is known, and held to the statement there.
fn shown_past(context: &mut Context, condition: &Condition, held: &Term) -> Result<Lowered, Error> {
    let Condition {
        decision,
        holds,
        cases,
        ..
    } = condition;
    in_its_cases(context, cases, held, |context| {
        let answer = context.fresh(None);
        let met = case_of(context, embed(decision), *holds);
        let shown = qed(context);
        let shown = in_its_cases(context, &[(decision.clone(), *holds)], held, |_| Ok(shown))?;

        Ok(Lowered::let_(
            &answer,
            met,
            shown,
            Lowered::free_var(&answer),
        ))
    })
}

/// What `within` answers in `cases`, a match on each condition, outermost first, with that in the arm of the case it was in and `held` refuted in the other: the fact it holds, whose own match on the condition comes to the value it did not come out as there.
///
/// **A condition those before it decide is no case.** `strict`, a definition that is `true`, computes to it wherever it stands, and `b || x == 1` does where `b` is `true`. No checker records an equation of a match on what computes, so its other arm would refute nothing, though no value takes it. So each condition is read where the match on it would stand, the cases before it in force as the arms around it put them ([`refine_case`]): one that computes to what it came out as is passed by, since the fact computes past it as well, and one that computes to the other value leaves the fact refuted as it stands there, whatever is asked.
///
/// `within` is asked where those cases are in force too, so what it writes in cases of its own is read past these.
fn in_its_cases(
    context: &mut Context,
    cases: &[(Term, bool)],
    held: &Term,
    within: impl FnOnce(&mut Context) -> Result<Lowered, Error>,
) -> Result<Lowered, Error> {
    let Some(((condition, taken), after)) = cases.split_first() else {
        return within(context);
    };
    match reduce_with(context, condition)?.as_bool() {
        Some(came) if came == *taken => {
            return recurse(|| in_its_cases(context, after, held, within));
        }
        Some(_) => return Ok(eliminate(context, embed(held))),
        None => {}
    }

    let refuted = eliminate(context, embed(held));
    let goal = Lowered::hole(context.mint_metavar());
    let proof = context.with_frame(|context| {
        let case = Term::intrinsic(Intrinsic::Bool(*taken));
        refine_case(context, condition, [&case, &case], &[])?;

        recurse(|| in_its_cases(context, after, held, within))
    })?;
    let (at_false, at_true) = match taken {
        true => (refuted, proof),
        false => (proof, refuted),
    };

    Ok(Lowered::bool_match(
        embed(condition),
        goal,
        at_false,
        at_true,
    ))
}

/// `term` with what `inner` holds for a part put for that part, wherever it stands.
fn put_for(inner: &HashMap<Term, Term>, term: &Term) -> Term {
    if let Some(put) = inner.get(term) {
        return put.clone();
    }
    let inner = inner.clone();

    term.traverse(&mut Visit::rewriting_shared(Box::new(
        move |_, part: &Term| inner.get(part).cloned(),
    )))
}

/// `term` with what `put` answers of each proof it holds in the place of that one ([`with_parts_at_types`]). One that is a variable already, or proves a closed proposition, checks as it stands.
fn at_proofs(
    context: &mut Context,
    term: &Term,
    mut put: impl FnMut(&mut Context, &PartAtType) -> Result<Option<Term>, Error>,
) -> Result<Term, Error> {
    if !term.has_local_free() {
        return Ok(term.clone());
    }

    with_parts_at_types(context, term, |context, placed| {
        let asked = !matches!(&**placed.part, Subterm::Var(_))
            && placed.type_.has_local_free()
            && is_prop(context, placed.type_)?;

        match asked {
            true => put(context, placed),
            false => Ok(None),
        }
    })
}

/// Whether `statement` equates two proofs, which are one value and rewrite nothing.
pub fn equates_proofs(context: &mut Context, statement: &Term) -> Result<bool, Error> {
    let reduced = reduce_with(context, statement)?;
    let family = Global::Authored(context.syntax().equality.family.authored());
    let [carrier, ..] = equation_of(family, &reduced).expect("a part is stated by an equation");
    let carrier = carrier.clone();

    is_prop(context, &carrier)
}

/// A proof of `statement`, that two parts of the values `fact` equates are one, or a bound that holds by computing once they are, by the match on its proof: where one of the two is a variable the match solves. It serves a part of whatever type, those the parts beside it decide among them.
fn solved_part(
    context: &mut Context,
    fact: &Stated,
    statement: &Term,
) -> Result<Option<Term>, Error> {
    let equality = context.syntax().equality;
    let result = Lowered::hole(context.mint_metavar());
    let matched = Lowered::induct_match_marked(
        Global::Authored(equality.family.authored()),
        embed(&fact.proof),
        result,
        [(
            Atom::from("refl"),
            Vec::<(Plicity, Free)>::new(),
            Lowered::apply(super::global(equality.refl), Vec::<Lowered>::new()),
        )],
        None,
    );

    proved_as(context, statement, matched)
}

/// A proof of `statement`, that what stands at `part` in the two values `fact` equates is one, by a congruence: the function that reads the part, of the two values. It asks no variable of either, so it serves a part whose name another match took apart since, and it serves none whose type the parts beside it decide, which such a function has no type for, nor one of a structure whose module keeps its fields.
///
/// The function answers the part of the value the fact is of at every other constructor and for a run with fewer elements, or that run itself where what follows is read.
fn read_part(
    context: &mut Context,
    fact: &Stated,
    statement: &Term,
    part: &Part,
) -> Result<Option<Term>, Error> {
    let equality = context.syntax().equality;
    if !in_scope(context, &[equality.sym, equality.cong]) {
        return Ok(None);
    }
    let Some((carrier, side)) = fact.built(context)? else {
        return Ok(None);
    };
    let value = context.fresh(None);
    let read = match &*side {
        Subterm::Variant(side) => match read_payload(context, side, part.place, &value) {
            Some(read) => read,
            None => return Ok(None),
        },
        Subterm::Struct(_) | Subterm::Tuple(_) => {
            let reduced = reduce_with(context, &carrier)?;
            let Layout::Fields(fields, structure) = layout(context, &reduced)? else {
                return Ok(None);
            };
            // As of a payload, the function has one type for the part, whatever stands beside it.
            if fields
                .entry_type(part.place)
                .expect("a part stands at a place of its value")
                .reach()
                > 0
            {
                return Ok(None);
            }

            embed(&field_read(
                Term::free_var(&value),
                structure.as_ref(),
                part.place,
            ))
        }
        Subterm::Intrinsic(side) => read_run(context, side, part, &value),
        _ => unreachable!("a built value is a case, a structure's literal, a tuple or a run"),
    };
    let read = Lowered::func([(value, embed(&carrier))], read);
    // The fact goes from the value to the arm's case, and the statement from the arm's name to the part.
    let turned = Lowered::apply(super::global(equality.sym), [embed(&fact.proof)]);
    let congruence = Lowered::apply(super::global(equality.cong), [read, turned]);

    submit(context, &congruence, statement)
}

/// What `value`, a run as `side` is, holds at the place of `part`: the match a reader would write, `[_, _, x, .._]` for the third element and `[_, _, _, ..rest]` for what follows three. For a run with fewer it answers the element the fact's value holds there, or that run itself.
fn read_run(context: &mut Context, side: &Intrinsic, part: &Part, value: &Free) -> Lowered {
    let read = context.fresh(None);
    let mut written = vec![LoweredPattern::WILDCARD.into(); part.place];
    let (rest, otherwise) = match part.elements == Some(part.place) {
        true => (LoweredSlot::Binder, Lowered::free_var(value)),
        false => {
            written.push(LoweredPattern::Binder.into());

            (LoweredSlot::Wildcard, embed(&part.part))
        }
    };
    let elements = LoweredElements::Open {
        first: Box::new(written.remove(0)),
        then: written,
        rest,
    };
    let begins = match Sequence::of(side).expect("a run taken apart is a list or a `Bytes`") {
        Sequence::List(_) => LoweredPattern::List(elements),
        Sequence::Bytes => LoweredPattern::Bytes(elements),
    };

    Lowered::matrix(Matrix {
        head: Lowered::free_var(value),
        arms: vec![
            written_arm(begins, &[&read], Lowered::free_var(&read)),
            written_arm(LoweredPattern::WILDCARD, &[], otherwise),
        ],
    })
}

/// What `value`, of the case `side` is of, holds at `place`: the match on it, which answers the part of `side` at every other case. `None` where the part's type names one before it.
fn read_payload(
    context: &mut Context,
    side: &Variant,
    place: usize,
    value: &Free,
) -> Option<Lowered> {
    let decl = context
        .induct_decl(&side.name)
        .expect("a constructed value's family is declared");
    let several = decl.constructor_order().count() > 1;
    let payload = decl
        .constructor(&side.tag)
        .expect("a constructed value's constructor is its family's")
        .open(&side.params);
    // The function that reads the part has one type for it, whatever stands beside it.
    if payload
        .entry_type(place)
        .expect("a part stands at a place of its payload")
        .reach()
        > 0
    {
        return None;
    }
    let marks = decl
        .payload_plicities(&side.tag)
        .expect("a constructed value's constructor is its family's");
    let binders = marks
        .iter()
        .map(|_| context.fresh(None))
        .collect::<Vec<_>>();
    let result = Lowered::hole(context.mint_metavar());

    Some(Lowered::induct_match_marked(
        side.name,
        Lowered::free_var(value),
        result,
        [(
            side.tag.clone(),
            marks
                .into_iter()
                .zip(binders.iter().copied())
                .collect::<Vec<_>>(),
            Lowered::free_var(&binders[place]),
        )],
        several.then(|| embed(&side.payload[place])),
    ))
}

/// Whether `proof` is one of `statement` where the context stands, with nothing it solves kept: what a proof that stands in an arm of a term's own is asked before it is handed to a function applied outside that arm.
pub fn is_proof_of(context: &mut Context, proof: &Term, statement: &Term) -> Result<bool, Error> {
    context.asking(|context| Ok(proved_as(context, statement, embed(proof))?.is_some()))
}

/// `proof` as a proof of `statement`, what it solves kept, or `None` where it is none, which is an answer: nothing is kept, and nothing is noted of it as a mistake of the compiler's.
pub fn proved_as(
    context: &mut Context,
    statement: &Term,
    proof: Lowered,
) -> Result<Option<Term>, Error> {
    let answer = context.fresh(None);

    stated(
        context,
        &Lowered::let_(&answer, embed(statement), proof, Lowered::free_var(&answer)),
    )
}

/// Put the equation `fact` has come to among `equations`, where it is one they do not hold: ahead of the one the fact was, so that what it leads to is put in one rewrite and not link by link, and that one stays behind it for a statement the shorter does not check in. Whether it replaces what no equation did: one that only shortens another has nothing read again.
fn tells(
    context: &mut Context,
    equations: &mut Vec<Equation>,
    fact: &Stated,
) -> Result<bool, Error> {
    let Some(equation) = fact.equation(context)? else {
        return Ok(false);
    };
    if equations.iter().any(|known| known.states(&equation)) {
        return Ok(false);
    }
    let side = equation.side.hash_up_to_universes();
    let told = !equations
        .iter()
        .any(|known| known.side.hash_up_to_universes() == side);
    let at = equations
        .iter()
        .position(|known| known.of == fact.of)
        .unwrap_or(equations.len());
    equations.insert(at, equation);

    Ok(told)
}

/// `Eq()(scrutinee, case)`.
fn equation(context: &Context, scrutinee: &Term, case: &Term) -> Lowered {
    let family = super::global(context.syntax().equality.family);

    Lowered::apply(
        Lowered::apply(family, Vec::<Lowered>::new()),
        [embed(scrutinee), embed(case)],
    )
}

/// Whether `term` names a member of the recursion being elaborated. A proof that calls one is asked whether that call descends, as any call is, and its reader never wrote it, so such a proof is not kept.
fn names_a_member(context: &Context, term: &Term) -> bool {
    context
        .group_members()
        .iter()
        .any(|(_, member)| term.mentions_free(member))
}
