//! *Steps*: what an arm's equations say past what the certifier solves, written at the arm's head as matches on equations.
//!
//! An arm holds its scrutinee's indices to its case's, and the certifier learns one thing of that: a variable against a term that does not hold it is that term. `Eq()(q.0, 0)` says as much of `q.0`, which is no variable. Taken apart here, it does:
//!
//! ```text
//! ((a: Nat, b: Nat, whole: Eq()((a, b), q)) =>
//!     let answer: T = match whole | refl() => match e | refl() => body end end;
//!     answer)(q.0, q.1, Eq/refl())
//! ```
//!
//! The first match solves `q` to `(a, b)`, so that `e` equates `a` with `0`, and the second solves `a`: both checkers read `body` in an arm where the one rule has solved them, and nothing is carried along an equation where it is used.
//!
//! **Worked out first, and then written.** [`Steps::of`] solves the equations on terms, each solution in force as the arm it stands for will have it, and writes nothing; [`Steps::around`] writes what a solution or a refutation came of. So a record opened for nothing, or an equation between each two elements of two lists, leaves nothing in the arm.
//!
//! **What stands is told once.** An equation that stands as it came is no step: the prover reads it off the matched value, or off the proof that states it. One a step made is in the scope of the arm's body, and is a line above it where the body reads it.
//!
//! **What no arm holds to its case is handed over.** What a case says of an index is read off the value matched, which the arm holds to its case. It holds a proof to none, any two being one, and to none either a value under which no equation is recorded ([`Context::records_of`]): one that names no local, as a definition gives, which computes, so does `mk(m)` in an arm that solves `m` to `0`, and a variable an arm around has solved to a constructor's value, which is that value already. One whose parts stand for themselves is its arm at them, and is told nothing ([`Scrutinee::is_read`]). So where what a case says comes to a step, a match on one is the body of a function that takes it, a variable for each index that is told, and the equation of the two ([`Handed`]).
//!
//! **Written in Core, at the universe of what is equated.** As surface text a `Type` in a record's field forgets the level it stands at, and the two checkers would read two. And what is written, its text says: a function applied where it stands ends in a line that states the type of what it answers ([`stating`]), nothing names what nothing reads, and a side a step starts from is written as it computes.

use {
    super::{
        Front, NominalSplit, Scrutinee, SequenceSplit, absurd,
        circles::{leads_back, may_be_led_back_to},
        names_read, open_payload, over_its_value,
    },
    crate::{
        Context, DEAD_ARM_ALLOWANCE, Error, Expectation, Layout, Mode, abstract_occurrences,
        arm_spelling, check, field_read, is_prop, layout, locals_outside_spines, one_once_joined,
        reduce_with, solve_case_indices, written_sort_of, zonk_solved_term_metas,
    },
    curios_common::Plicity,
    curios_core::{
        Atom, Bound, Build, Carrier, Cases, Entry, Field, Free, Global, InductArm, InductType,
        Intrinsic, Many, Match, Nat, Proj, Scope, Sort, Subterm, Telescope, Term, Two, Universes,
        Variant, goal_at,
    },
    curios_rules::{Invert, another_case},
    curios_surface::{Lowered, Unsaid, embed, embed_unplaced, embed_unsaid},
    std::{
        collections::{BTreeSet, VecDeque},
        iter, mem,
    },
};

/// Two terms an arm holds a proof are one, at the universe of what they are.
#[derive(Clone)]
pub struct Equated {
    proof: Term,
    universes: Universes,
    carrier: Term,
    sides: [Term; 2],
    /// Whether a step made it, so that nothing else in the arm tells it.
    made: bool,
}

/// A part of a value, read off it: `read`, of type `type_`, over `value`.
struct PartRead {
    value: Free,
    type_: Term,
    read: Term,
    /// Whether it is a part beside the ones its type names, `((n,), v)` of a `v` typed at `n`: a pair is of one type whatever the value is, and `v` is not.
    beside: bool,
}

/// An equation of an arm's that is still to be read.
enum Left {
    Equation(Equated),
    /// One of two parts, each beside the ones its type names: it says the parts are one where the ones they are typed by are, and nothing before.
    Beside(Equated),
}

/// What two terms are to one another by how they are built.
enum Compared {
    /// Values of two cases, which are never one.
    Apart,
    /// One exactly where each of these parts is.
    Parts(Vec<PartRead>),
    Stuck,
}

/// A record solved to the literal of its own fields, each a variable.
#[derive(Clone)]
struct RecordOpened {
    fields: Vec<(Free, Term)>,
    /// What the fields are where the arm stands: the record's own reads.
    reads: Vec<Term>,
    /// The name `by` is held under.
    whole: Free,
    /// The equation of the literal with the record, in that order: the arm's own variable is then the literal, and stands for the record in nothing a reader is shown.
    by: Equated,
}

/// One thing an arm's equations come to.
#[derive(Clone)]
enum StepTaken {
    Opens(RecordOpened),
    /// The variable is what the equation holds it to.
    Solves(Free, Equated),
    /// The equation is of two values that are never one, so no run comes to the arm.
    Refutes(Equated),
}

/// What an arm's equations come to, in the order they are written.
#[derive(Default)]
pub struct Steps {
    taken: VecDeque<StepTaken>,
    /// What is neither solved nor refuted.
    standing: Vec<Equated>,
    /// The variables the goal around them follows ([`followed`]).
    followed: Vec<Free>,
}

/// The variables an arm's goal follows, `targets` what the case has for `indices`, those of what is matched, as they are solved where the context stands: each variable that is an index, where the first index it is reads as another term.
///
/// **By the first index alone, and by an index alone.** Over `At(g(n), n)` against `(k, k)`, a goal `P(n)` is over what the case has in the place `n` stands in, `g(n)`, and an arm answers it by a `P(g(n))`. Over `At(n, g(n))` the case has `n` itself there, and the arm answers the goal as it is written: that `n` is `g(n)` as well is a fact of the arm, as it is where two pairs that hold the two are one, and a fact moves no goal.
pub fn followed(context: &Context, indices: &[Term], targets: &[Term]) -> Vec<Free> {
    let mut met = BTreeSet::new();

    indices
        .iter()
        .zip(targets)
        .filter_map(|(index, target)| {
            let name = variable(index).filter(|name| met.insert(*name))?;

            (variable(&arm_spelling(context, target)) != Some(name)).then_some(name)
        })
        .collect()
}

/// The function a match on a proof, or on a value no arm holds to its case, is the body of:
///
/// ```text
/// ((s: Nat, held: Same(p.0, s), e: Eq()(q.1, s)) =>
///     let answer: T = match held | same() => … end;
///     answer)(q.1, h, Eq/refl())
/// ```
///
/// A goal over the value is stated over `held`, taken back along the equations to the type the value has ([`taken_back`]): the arms' goals are then over their cases, and the call's is the goal as it was, each by computing.
pub struct Handed {
    parameters: Vec<(Free, Term)>,
    arguments: Vec<Term>,
    held: Scrutinee,
    /// Whether it is a proof, any other of which a goal reads as it.
    is_proof: bool,
}

/// What is written ahead of a match, for its arms to read what none of them says.
pub enum WrittenAhead {
    /// What the equation its scrutinee proves comes to.
    Steps(Steps),
    Handed(Box<Handed>),
}

fn equality(context: &Context) -> Global {
    Global::Authored(context.syntax().equality.family.authored())
}

fn refl() -> Atom {
    Atom::from("refl")
}

/// `value` beneath a line that states its type: a function applied where it stands is read for what it answers with nothing expected of it, so its text is to say so.
pub fn stating(context: &mut Context, type_: Term, value: Term) -> Term {
    let answer = context.fresh(None);

    Term::let_block(vec![(answer, type_, value)], Term::free_var(&answer))
}

impl Equated {
    /// Whether `name` is a variable put for an index a value is handed over with, this the equation that tells it.
    pub fn puts(&self, name: &Free) -> bool {
        self.sides[1].mentions_free(name)
    }

    /// Each variable so put, with the index it is put for.
    pub fn put_for(&self) -> Vec<(Free, Term)> {
        let of = |(index, put): (&Term, &Term)| variable(put).map(|put| (put, index.clone()));
        let [index, put] = &self.sides;

        match (&**index, &**put) {
            (Subterm::Tuple(indices), Subterm::Tuple(puts)) => indices
                .fields
                .iter()
                .zip(&puts.fields)
                .filter_map(of)
                .collect(),
            _ => of((index, put)).into_iter().collect(),
        }
    }

    /// The equation `proof` proves, `type_` its type as it reduces, or `None` where that is none.
    pub fn proved_by(context: &Context, proof: &Term, type_: &Term) -> Option<Self> {
        let Subterm::InductType(InductType {
            name,
            universes,
            params,
            indices,
        }) = &**type_
        else {
            return None;
        };
        let ([carrier], [left, right]) = (params.as_slice(), indices.as_slice()) else {
            return None;
        };

        (*name == equality(context)).then(|| Self {
            proof: proof.clone(),
            universes: universes.clone(),
            carrier: carrier.clone(),
            sides: [left.clone(), right.clone()],
            made: false,
        })
    }

    /// The equation of `sides`, terms of `carrier`, that `proof` proves of the two as `prove` writes it, or `None` where the sort of `carrier` is not decided yet, which is what an equation is stated at.
    pub fn of(
        context: &mut Context,
        carrier: &Term,
        sides: [Term; 2],
        prove: impl FnOnce(&mut Context, &Universes) -> Term,
    ) -> Result<Option<Self>, Error> {
        let Some(universes) = Self::universes_of(context, carrier)? else {
            return Ok(None);
        };

        Ok(Some(Self {
            proof: prove(context, &universes),
            universes,
            carrier: carrier.clone(),
            sides,
            made: false,
        }))
    }

    /// What an equation at `carrier` is stated at, or `None` where the sort of `carrier` is not decided yet.
    fn universes_of(context: &mut Context, carrier: &Term) -> Result<Option<Universes>, Error> {
        let sort = written_sort_of(context, carrier).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(carrier.clone(), refusal)
            })
        })?;

        Ok(sort.map(|sort| Universes {
            levels: vec![sort.level],
            qualities: vec![sort.quality],
        }))
    }

    /// The sort of an equation at `universes`: `Prop` at the level of its carrier, the one level an equation has.
    pub fn sort_at(universes: &Universes) -> Term {
        let [level] = universes.levels.as_slice() else {
            unreachable!("an equation is at the level of its carrier alone");
        };

        Sort::prop_at(level.clone()).term()
    }

    /// `Eq()(left, right)` at `carrier`.
    pub fn stating_at(
        context: &Context,
        (universes, carrier): (&Universes, &Term),
        [left, right]: [&Term; 2],
    ) -> Term {
        Term::induct_type_at(
            equality(context),
            universes.clone(),
            [carrier.clone()],
            [left.clone(), right.clone()],
        )
    }

    /// `refl()` of `value` at `carrier`.
    pub fn reflexive_at(
        context: &Context,
        (universes, carrier): (&Universes, &Term),
        value: &Term,
    ) -> Term {
        Term::variant_at(
            equality(context),
            universes.clone(),
            [carrier.clone()],
            refl(),
            [value.clone()],
        )
    }

    /// What it proves, as a type.
    pub fn stated(&self, context: &Context) -> Term {
        let [left, right] = &self.sides;

        Self::stating_at(context, (&self.universes, &self.carrier), [left, right])
    }

    /// The statement and its proof.
    pub fn into_stated(self, context: &Context) -> (Term, Term) {
        (self.stated(context), self.proof)
    }

    /// The equation of the two parts `part` reads off its sides, by the function that reads one, or `None` where the sort of the part's type is not decided yet:
    ///
    /// ```text
    /// ((x: C, e: Eq()(a, x)) => let answer: Eq()(part(a), part(x)) = match e | refl() => Eq/refl() end; answer)(b, proof)
    /// ```
    fn at_part(&self, context: &mut Context, part: &PartRead) -> Result<Option<Self>, Error> {
        let [a, b] = &self.sides;
        let at = |side: &Term| part.read.substitute(&[(part.value, side.clone())]);
        let from = reduce_with(context, &at(a))?;
        let [any, held] = [(); 2].map(|()| context.fresh(None));
        let any_term = Term::free_var(&any);
        let held_at = Self::stating_at(context, (&self.universes, &self.carrier), [a, &any_term]);
        let sides = [from.clone(), at(b)];

        let equated = Self::of(context, &part.type_, sides, |context, universes| {
            let at_part = (universes, &part.type_);
            let answered = Self::stating_at(context, at_part, [&from, &at(&any_term)]);
            let reflexive = Self::reflexive_at(context, at_part, &from);
            let matched = Self::matched_reflexive(
                context,
                Term::free_var(&held),
                (answered.clone(), held_at.clone()),
                reflexive,
            );

            Term::apply(
                Term::func(
                    vec![(any, self.carrier.clone()), (held, held_at)],
                    stating(context, answered, matched),
                ),
                [b.clone(), self.proof.clone()],
            )
        })?;

        Ok(equated.map(|equated| Self {
            made: true,
            ..equated
        }))
    }

    /// The equation of two parts, from this one of the two each beside the ones its type names, or `None` where those are not one yet. With `(c, x)` and `(d, y)` its sides:
    ///
    /// ```text
    /// ((w: P, h: Eq()((c, x), w)) =>
    ///     let answer: (e: Eq()(c, w.0)) -> Eq()(moved(w.0, e), w.1) = match h | refl() => (e) => Eq/refl() end;
    ///     answer)((d, y), proof)(Eq/refl())
    /// moved(m, e) = ((m, e: Eq()(c, m)) => let answer: T(m) = match e | refl() => x end; answer)(m, e)
    /// ```
    ///
    /// Of `x` and `w.1` nothing can be said as they are, being of two types; and `moved(c, e)` is `x` whatever proves `c` itself, two proofs of an equation being one.
    fn past_what_types_it(&self, context: &mut Context) -> Result<Option<Self>, Error> {
        let Layout::Fields(telescope, None) = layout(context, &self.carrier)? else {
            unreachable!("a part beside the ones its type names is of a pair's type");
        };
        let pair = entries(context, telescope);
        let [(ones_name, ones_type), (_, type_)] = pair.as_slice() else {
            unreachable!("a pair has two parts");
        };
        let type_at = |ones_are: Term| type_.substitute(&[(*ones_name, ones_are)]);
        let mut halves = Vec::with_capacity(self.sides.len());
        for side in &self.sides {
            let [ones, part] = [0, 1].map(|place| Term::proj(side.clone(), place));
            halves.push([reduce_with(context, &ones)?, reduce_with(context, &part)?]);
        }
        let [[c, x], [d, y]] = halves.as_slice() else {
            unreachable!("an equation has two sides");
        };
        let one = one_once_joined(context, c, d, false).map_err(|error| {
            Error::from_reduce(error, |refusal| {
                Error::reduce_exhausted(self.stated(context), refusal)
            })
        })?;
        if !one {
            return Ok(None);
        }
        let sides = [c.clone(), d.clone()];
        let ones = Self::of(context, ones_type, sides, |context, universes| {
            Self::reflexive_at(context, (universes, ones_type), c)
        })?;
        let Some(ones) = ones else {
            return Ok(None);
        };
        let c_is = |context: &Context, other: &Term| {
            Self::stating_at(context, (&ones.universes, ones_type), [c, other])
        };

        // The function is of a pair whatever its ones are, so at the level its part is typed at of any, which may stand above the one of `d`.
        let universes = context.with_frame(|context| {
            context.assume(ones_name, ones_type);

            Self::universes_of(context, type_)
        })?;
        let Some(universes) = universes else {
            return Ok(None);
        };
        let proof = {
            let universes = &universes;
            let [any, held, given, moved_to, by, arm_given] = [(); 6].map(|()| context.fresh(None));
            let [any_ones, any_part] = [0, 1].map(|place| Term::proj(Term::free_var(&any), place));
            let moved = {
                let to = Term::free_var(&moved_to);
                let by_type = c_is(context, &to);
                let matched = Self::matched_reflexive(
                    context,
                    Term::free_var(&by),
                    (type_at(to.clone()), by_type.clone()),
                    x.clone(),
                );

                Term::apply(
                    Term::func(
                        vec![(moved_to, ones_type.clone()), (by, by_type)],
                        stating(context, type_at(to), matched),
                    ),
                    [any_ones.clone(), Term::free_var(&given)],
                )
            };
            let any_type = type_at(any_ones.clone());
            let answered = Term::func_type(
                [(given, c_is(context, &any_ones))],
                Self::stating_at(context, (universes, &any_type), [&moved, &any_part]),
            );
            let [left, _] = &self.sides;
            let held_at = Self::stating_at(
                context,
                (&self.universes, &self.carrier),
                [left, &Term::free_var(&any)],
            );
            let answer = Term::func(
                [(arm_given, c_is(context, c))],
                Self::reflexive_at(context, (universes, &type_at(c.clone())), x),
            );
            let matched = Self::matched_reflexive(
                context,
                Term::free_var(&held),
                (answered.clone(), held_at.clone()),
                answer,
            );
            let [_, right] = &self.sides;
            let past = Term::apply(
                Term::func(
                    vec![(any, self.carrier.clone()), (held, held_at)],
                    stating(context, answered, matched),
                ),
                [right.clone(), self.proof.clone()],
            );

            Term::apply(past, [ones.proof.clone()])
        };

        Ok(Some(Self {
            proof,
            universes,
            carrier: type_at(d.clone()),
            sides: [x.clone(), y.clone()],
            made: true,
        }))
    }

    /// The match on `held`, an equation's proof at `stated`, that answers `body` at `goal` in its one arm.
    fn matched_reflexive(
        context: &mut Context,
        held: Term,
        (goal, stated): (Term, Term),
        body: Term,
    ) -> Term {
        let payload = context.fresh(None);
        let arm = InductArm::new(
            Scope::close(Many(1), &[&payload], body),
            vec![Plicity::Implicit],
        );

        Term::from(Subterm::Match(Match {
            head: held,
            goal,
            cases: Cases::Induct {
                family: equality(context),
                cases: vec![(refl(), arm)],
                default: None,
                stated: Some(stated),
            },
        }))
    }

    fn substitute(&self, by: &[(Free, Term)]) -> Self {
        Self {
            proof: self.proof.substitute(by),
            universes: self.universes.clone(),
            carrier: self.carrier.substitute(by),
            sides: self.sides.each_ref().map(|side| side.substitute(by)),
            made: self.made,
        }
    }

    /// What it solves `name`, one of its sides, to: the other.
    fn solved_to(&self, name: &Free) -> &Term {
        let [a, b] = &self.sides;

        match variable(a) == Some(*name) {
            true => b,
            false => a,
        }
    }

    /// The variable it solves, with what it solves it to, where the certifier's one rule does and nothing leads back to the variable ([`leads_back`]).
    fn solution(&self, context: &Context) -> Option<(Free, Term)> {
        let [a, b] = &self.sides;

        [(a, b), (b, a)].into_iter().find_map(|(side, other)| {
            let name = variable(side)?;

            (context.assumption(&name).is_some() && !leads_back(context, &name, other))
                .then(|| (name, other.clone()))
        })
    }

    /// The first record a side reads a field of that opens, over its fields, put in force as the arm that solves its variable will have it: `q` of `q.0.1`.
    ///
    /// A record the literal of its fields reaches opens to nothing the certifier would read, since the step is a match whose case solves the variable: `m` of an `M(A)`, in the arm of a match on `remove(@A, m.root)`, whose case may hold `m` and is known of a term that names `A`, as the literal does.
    fn opened(&self, context: &mut Context) -> Result<Option<RecordOpened>, Error> {
        for name in self.sides.iter().filter_map(record_read) {
            let Some(type_) = context.assumption(&name).cloned() else {
                continue;
            };
            let type_ = reduce_with(context, &type_)?;
            let Some(opened) = RecordOpened::of(context, name, &type_)? else {
                continue;
            };
            let [literal, _] = &opened.by.sides;
            if leads_back(context, &name, literal) {
                continue;
            }
            opened.put_in_force(context);

            return Ok(Some(opened));
        }

        Ok(None)
    }

    /// What its two sides, each as it reduces, are to one another.
    fn compared(&self, context: &mut Context) -> Result<Compared, Error> {
        let [a, b] = &self.sides;
        if another_case(context, a, b)? || another_case(context, b, a)? {
            return Ok(Compared::Apart);
        }

        self.taken_apart(context)
    }

    /// The equation of the lengths of its two sides where it refutes them, one a word met inside the other: a length against itself and a number more. `None` where they are no words, and where the lengths say nothing by themselves: read as a fact, such an equation would be named in a report, and nobody wrote it.
    pub fn of_lengths_apart(self, context: &mut Context) -> Result<Option<Self>, Error> {
        let Some(lengths) = self.of_lengths(context)? else {
            return Ok(None);
        };
        let read = lengths.clone().reduced(context)?;
        let [(more, length), (less, itself)] = read.sides.each_ref().map(Nat::decompose);

        Ok((more != less && length == itself).then_some(lengths))
    }

    /// The equation of the lengths of its two sides, or `None` where they are no words.
    fn of_lengths(self, context: &mut Context) -> Result<Option<Self>, Error> {
        let value = context.fresh(None);
        let word = Term::free_var(&value);
        let carrier = reduce_with(context, &self.carrier)?;
        let length = match &*carrier {
            Subterm::Intrinsic(Intrinsic::ListType(element)) => Intrinsic::ListLen {
                element: element.clone(),
                list: word,
            },
            Subterm::Intrinsic(Intrinsic::BytesType) => Intrinsic::BytesLen(word),
            _ => return Ok(None),
        };

        self.at_part(
            context,
            &PartRead {
                value,
                type_: Term::intrinsic(Intrinsic::NatType),
                read: Term::intrinsic(length),
                beside: false,
            },
        )
    }

    /// The equation of the parts at `place` of its two sides, one constructor or literal having built both, each as it reduces: `None` where a part is typed by others that are not one, or the sort of its type is not decided yet.
    pub fn part(self, context: &mut Context, place: usize) -> Result<Option<Self>, Error> {
        let equated = self.reduced(context)?;
        let Compared::Parts(parts) = equated.taken_apart(context)? else {
            return Ok(None);
        };
        let part = parts
            .get(place)
            .expect("a part stands at a place of its value");
        let Some(at_part) = equated.at_part(context, part)? else {
            return Ok(None);
        };

        match part.beside {
            true => at_part.past_what_types_it(context),
            false => Ok(Some(at_part)),
        }
    }

    /// The same equation, each side as it reduces.
    fn reduced(self, context: &mut Context) -> Result<Self, Error> {
        let [a, b] = &self.sides;
        let sides = [reduce_with(context, a)?, reduce_with(context, b)?];

        Ok(Self { sides, ..self })
    }

    /// What its two sides, each as it reduces and no two cases, say of one another: their parts, where one constructor or literal built them.
    fn taken_apart(&self, context: &mut Context) -> Result<Compared, Error> {
        let [a, b] = &self.sides;
        match (&**a, &**b) {
            (Subterm::Variant(this), Subterm::Variant(that)) if this.tag == that.tag => {
                parts_of_payload(context, this)
            }
            (Subterm::Tuple(_) | Subterm::Struct(_), _)
            | (_, Subterm::Tuple(_) | Subterm::Struct(_)) => {
                let type_ = reduce_with(context, &self.carrier)?;

                Ok(match layout(context, &type_)? {
                    Layout::Fields(telescope, structure) => {
                        let entries = entries(context, telescope);
                        let value = context.fresh(None);
                        let reads = entries
                            .iter()
                            .enumerate()
                            .map(|(place, (field, _))| {
                                let value = Term::free_var(&value);

                                (*field, field_read(value, structure.as_ref(), place))
                            })
                            .collect::<Vec<_>>();

                        Compared::Parts(parts_of(context, value, &entries, |_, part| {
                            part.substitute(&reads)
                        }))
                    }
                    Layout::Whole | Layout::Closed => Compared::Stuck,
                })
            }
            (Subterm::Intrinsic(_), Subterm::Intrinsic(_)) => {
                let type_ = reduce_with(context, &self.carrier)?;
                match &*type_ {
                    Subterm::Intrinsic(Intrinsic::ListType(element)) => {
                        Ok(parts_of_sequence(context, &type_, Some(element), [a, b]))
                    }
                    Subterm::Intrinsic(Intrinsic::BytesType) => {
                        Ok(parts_of_sequence(context, &type_, None, [a, b]))
                    }
                    Subterm::Intrinsic(Intrinsic::NatType) => {
                        Ok(past_a_shared_floor(context, &type_, [a, b]))
                    }
                    _ => Ok(Compared::Stuck),
                }
            }
            _ => Ok(Compared::Stuck),
        }
    }
}

fn variable(term: &Term) -> Option<Free> {
    match &**term {
        Subterm::Var(var) => var.as_free().copied(),
        _ => None,
    }
}

/// The variable a chain of field reads stands on.
fn record_read(term: &Term) -> Option<Free> {
    match &**term {
        Subterm::Proj(Proj {
            head,
            field: Field::Tuple(_) | Field::Struct(..),
        }) => variable(head).or_else(|| record_read(head)),
        _ => None,
    }
}

/// Each of `entries`, a value's parts in their order, each a variable at its type, which may name the ones before it. `read` reads off `value` a term over them, given its type.
fn parts_of(
    context: &mut Context,
    value: Free,
    entries: &[(Free, Term)],
    read: impl Fn(&Term, &Term) -> Term,
) -> Vec<PartRead> {
    let mut parts = Vec::with_capacity(entries.len());
    for (place, (part, type_)) in entries.iter().enumerate() {
        let part = Term::free_var(part);
        // The parts its type names, and the ones their types do.
        let mut named = Vec::new();
        for entry in entries[..place].iter().rev() {
            if type_.mentions_free(&entry.0)
                || named
                    .iter()
                    .any(|(_, type_): &(Free, Term)| type_.mentions_free(&entry.0))
            {
                named.push(entry.clone());
            }
        }
        named.reverse();
        let beside = !named.is_empty();
        let (type_, part) = match beside {
            false => (type_.clone(), part),
            true => {
                let ones = context.fresh(None);
                let read_off = named
                    .iter()
                    .enumerate()
                    .map(|(place, (name, _))| (*name, Term::proj(Term::free_var(&ones), place)))
                    .collect::<Vec<_>>();
                let values = named
                    .iter()
                    .map(|(name, _)| Term::free_var(name))
                    .collect::<Vec<_>>();
                let itself = context.fresh(None);
                // A tuple type's binder is a label, by which it is told from another, and the tuple written of these parts has none.
                let mut unlabelled = Vec::with_capacity(named.len());
                let mut renamed = Vec::with_capacity(named.len());
                for (name, type_) in named {
                    let binder = context.fresh(None);
                    unlabelled.push((binder, type_.substitute(&renamed)));
                    renamed.push((name, Term::free_var(&binder)));
                }

                (
                    Term::tuple_type([
                        (ones, Term::tuple_type(unlabelled)),
                        (itself, type_.substitute(&read_off)),
                    ]),
                    Term::tuple([Term::tuple(values), part]),
                )
            }
        };
        parts.push(PartRead {
            value,
            read: read(&type_, &part),
            type_,
            beside,
        });
    }

    parts
}

/// The entries of `telescope`, each a variable at its type.
fn entries<B: Bound>(context: &mut Context, telescope: Telescope<B>) -> Vec<(Free, Term)> {
    let mut entries = Vec::with_capacity(telescope.len());
    let mut cursor = telescope.cursor();
    while let Some(Entry { hint, domain, .. }) = cursor.entry() {
        let entry = context.fresh(hint);
        cursor.advance(Term::free_var(&entry));
        entries.push((entry, domain));
    }

    entries
}

/// The parts of a value `side`'s constructor built, each read by a match on the value, which answers `side`'s own at every other case.
fn parts_of_payload(context: &mut Context, side: &Variant) -> Result<Compared, Error> {
    let declaration = context
        .induct_decl(&side.name)
        .expect("a constructed value's family is declared");
    let several = declaration.constructor_order().count() > 1;
    let payload = declaration
        .at(&side.universes)
        .payload(&side.tag, &side.params)
        .expect("a constructed value's constructor is its family's")
        .map_err(Error::from)?;
    let marks = payload.marks();
    let entries = entries(context, payload);
    let binders = marks
        .into_iter()
        .zip(entries.iter().map(|(binder, _)| *binder))
        .collect::<Vec<_>>();
    let own = entries
        .iter()
        .map(|(binder, _)| *binder)
        .zip(side.payload.iter().cloned())
        .collect::<Vec<_>>();
    let value = context.fresh(None);

    Ok(Compared::Parts(parts_of(
        context,
        value,
        &entries,
        |type_, part| {
            Term::induct_match_marked(
                side.name,
                Term::free_var(&value),
                type_.clone(),
                [(side.tag.clone(), binders.clone(), part.clone())],
                several.then(|| part.substitute(&own)),
            )
        },
    )))
}

/// The first element of two words that each open with one, and what follows it, read by a match on the word, which answers the first word's own where there is none.
fn parts_of_sequence(
    context: &mut Context,
    type_: &Term,
    element: Option<&Term>,
    [a, b]: [&Term; 2],
) -> Compared {
    let (Some((Front::Cons, own)), Some((Front::Cons, _))) =
        (SequenceSplit::apart(a), SequenceSplit::apart(b))
    else {
        return Compared::Stuck;
    };
    let [first, rest] = own.as_slice() else {
        unreachable!("a word that opens with an element has it and what follows it");
    };
    let value = context.fresh(None);
    let [atom, tail] = [(); 2].map(|()| context.fresh(None));
    let read = |type_: &Term, empty: &Term, binder: &Free| PartRead {
        value,
        type_: type_.clone(),
        read: Subterm::Match(Match {
            head: Term::free_var(&value),
            goal: type_.clone(),
            cases: Cases::FreeMonoid {
                carrier: {
                    let empty_case = empty.clone();
                    let cons_case = Scope::close(Two, &[&atom, &tail], Term::free_var(binder));
                    match element {
                        Some(element) => Carrier::List {
                            elem: element.clone(),
                            empty_case,
                            cons_case,
                        },
                        None => Carrier::Bytes {
                            empty_case,
                            cons_case,
                        },
                    }
                },
            },
        })
        .into(),
        beside: false,
    };
    let atom_type = element
        .cloned()
        .unwrap_or_else(|| Term::intrinsic(Intrinsic::ByteType));

    Compared::Parts(vec![
        read(&atom_type, first, &atom),
        read(type_, rest, &tail),
    ])
}

/// What two numbers are past the floor the two share, `x` and `2` of `x + 1` and `3`: the subtraction of it.
fn past_a_shared_floor(context: &mut Context, type_: &Term, [a, b]: [&Term; 2]) -> Compared {
    let shared = Nat::decompose(a).0.min(Nat::decompose(b).0);
    if shared.is_zero() {
        return Compared::Stuck;
    }
    let value = context.fresh(None);

    Compared::Parts(vec![PartRead {
        value,
        type_: type_.clone(),
        read: Term::intrinsic(Intrinsic::NatSub(
            Term::free_var(&value),
            Term::intrinsic(Intrinsic::Nat(Nat::new(shared))),
        )),
        beside: false,
    }])
}

impl RecordOpened {
    /// `name`, a variable of the record type `type_`, over its fields, or `None` where `type_` is no record's a program may read the fields of here.
    fn of(context: &mut Context, name: Free, type_: &Term) -> Result<Option<Self>, Error> {
        let Layout::Fields(telescope, structure) = layout(context, type_)? else {
            return Ok(None);
        };
        let record = Term::free_var(&name);
        let fields = entries(context, telescope);
        let values = fields
            .iter()
            .map(|(field, _)| Term::free_var(field))
            .collect::<Vec<_>>();
        let reads = (0..fields.len())
            .map(|place| field_read(record.clone(), structure.as_ref(), place))
            .collect();
        let literal = match structure {
            Some(structure) => Term::struct_at(
                structure.name,
                structure.universes.clone(),
                structure.params.clone(),
                values,
            ),
            None => Term::tuple(values),
        };
        let whole = context.fresh(None);
        let by = Equated::of(context, type_, [literal, record], |_, _| {
            Term::free_var(&whole)
        })?;

        Ok(by.map(|by| Self {
            fields,
            reads,
            whole,
            by: Equated { made: true, ..by },
        }))
    }

    /// The record as the arm that solves its variable has it: each field a variable at its type, which stands for the record's own read, and the record the literal of them.
    fn put_in_force(&self, context: &mut Context) {
        for ((field, type_), read) in self.fields.iter().zip(&self.reads) {
            context.assume(field, type_);
            context.hand(*field, read.clone());
        }
        context.refine_solved(&[self.solved()]);
    }

    /// The record's variable, with the literal of its fields.
    fn solved(&self) -> (Free, Term) {
        let [literal, record] = &self.by.sides;
        let record = variable(record).expect("a record is opened by its variable");

        (record, literal.clone())
    }

    fn holds(&self, name: &Free) -> bool {
        self.fields.iter().any(|(field, _)| field == name)
    }

    fn substitute(&self, by: &[(Free, Term)]) -> Self {
        Self {
            fields: self
                .fields
                .iter()
                .map(|(field, type_)| (*field, type_.substitute(by)))
                .collect(),
            reads: self.reads.iter().map(|read| read.substitute(by)).collect(),
            whole: self.whole,
            by: self.by.substitute(by),
        }
    }
}

impl StepTaken {
    /// What it solves, solved where the context stands, with nothing written.
    fn put_in_force(&self, context: &mut Context) {
        match self {
            Self::Opens(opened) => opened.put_in_force(context),
            Self::Solves(name, equated) => {
                context.refine_solved(&[(*name, equated.solved_to(name).clone())]);
            }
            Self::Refutes(_) => {}
        }
    }

    fn substitute(&self, by: &[(Free, Term)]) -> Self {
        match self {
            Self::Opens(opened) => Self::Opens(opened.substitute(by)),
            Self::Solves(name, equated) => Self::Solves(*name, equated.substitute(by)),
            Self::Refutes(equated) => Self::Refutes(equated.substitute(by)),
        }
    }

    /// Whether it solves a field of `opened`, or opens one in its turn.
    fn is_of(&self, opened: &RecordOpened) -> bool {
        match self {
            Self::Solves(name, _) => opened.holds(name),
            Self::Opens(inner) => {
                variable(&inner.by.sides[1]).is_some_and(|name| opened.holds(&name))
            }
            Self::Refutes(_) => false,
        }
    }
}

impl Steps {
    /// These steps around an arm whose goal follows `followed`.
    pub fn following(self, followed: Vec<Free>) -> Self {
        Self { followed, ..self }
    }

    /// What `equations` come to where the context stands, read on terms: nothing is written, and no scope is left changed. `closes` says that nobody wrote the arm, so equations that rule it out close it.
    pub fn of(context: &mut Context, equations: Vec<Equated>, closes: bool) -> Result<Self, Error> {
        if equations.is_empty() {
            return Ok(Self::default());
        }

        Ok(context
            .with_frame(|context| {
                let left = equations.into_iter().map(Left::Equation).collect();

                Self::worked_out(context, left, closes)
            })?
            .without_idle_records())
    }

    fn worked_out(
        context: &mut Context,
        mut left: VecDeque<Left>,
        closes: bool,
    ) -> Result<Self, Error> {
        let mut steps = Self::default();
        // The parts whose types are not one yet. What is left of them at the end is told by the equation they are read off, which nothing took from the arm.
        let mut waiting = Vec::new();
        while let Some(next) = left.pop_front() {
            let next = match next {
                Left::Equation(equated) => equated,
                Left::Beside(pair) => match pair.past_what_types_it(context)? {
                    Some(equated) => equated,
                    None => {
                        waiting.push(Left::Beside(pair));
                        continue;
                    }
                },
            };
            let read = next.clone().reduced(context)?;
            // Two proofs of one proposition are one value, and an open side is not told apart from anything yet.
            if context.any_unsolved(&read.sides) || is_prop(context, &read.carrier)? {
                continue;
            }
            let [a, b] = &read.sides;
            if one_once_joined(context, a, b, false).map_err(|error| {
                Error::from_reduce(error, |refusal| {
                    Error::reduce_exhausted(next.stated(context), refusal)
                })
            })? {
                continue;
            }
            if let Some((name, value)) = read.solution(context) {
                context.refine_solved(&[(name, value)]);
                steps.taken.push_back(StepTaken::Solves(name, read));
                // What stood is read again where a variable is solved.
                left.extend(waiting.drain(..));
                left.extend(steps.standing.drain(..).map(Left::Equation));
                continue;
            }
            if let Some(opened) = read.opened(context)? {
                steps.taken.push_back(StepTaken::Opens(opened));
                left.push_front(Left::Equation(next));
                continue;
            }
            match read.compared(context)? {
                Compared::Stuck => steps.set_aside(read),
                Compared::Apart if closes => {
                    steps.taken.push_back(StepTaken::Refutes(read));

                    return Ok(steps);
                }
                Compared::Apart => steps.set_aside(read),
                Compared::Parts(parts) => {
                    for part in parts.iter().rev() {
                        if let Some(equated) = read.at_part(context, part)? {
                            left.push_front(match part.beside {
                                true => Left::Beside(equated),
                                false => Left::Equation(equated),
                            });
                        }
                    }
                }
            }
        }

        // Read once nothing more is solved, and where no arm is written: an arm somebody wrote has the words themselves.
        if closes {
            for position in 0..steps.standing.len() {
                let lengths = steps.standing[position].clone().of_lengths_apart(context)?;
                steps.standing.extend(lengths);
            }
        }

        Ok(steps)
    }

    /// `equated`, each side as it reduces, among those left standing, once: a whole whose parts are equated beside it says again what one of them does.
    fn set_aside(&mut self, equated: Equated) {
        if !self
            .standing
            .iter()
            .any(|stood| stood.sides == equated.sides)
        {
            self.standing.push(equated);
        }
    }

    /// The steps without a record opened for nothing, none of whose fields is solved or opened in its turn: what came after reads the record's own fields.
    fn without_idle_records(mut self) -> Self {
        let mut kept = VecDeque::<StepTaken>::with_capacity(self.taken.len());
        while let Some(step) = self.taken.pop_back() {
            let StepTaken::Opens(opened) = &step else {
                kept.push_front(step);
                continue;
            };
            if kept.iter().any(|later| later.is_of(opened)) {
                kept.push_front(step);
                continue;
            }
            let by = opened
                .fields
                .iter()
                .map(|(field, _)| *field)
                .zip(opened.reads.iter().cloned())
                .collect::<Vec<_>>();
            kept = kept.iter().map(|later| later.substitute(&by)).collect();
            self.standing = self
                .standing
                .iter()
                .map(|equated| equated.substitute(&by))
                .collect();
        }
        self.taken = kept;

        self
    }

    /// What the equation `proof` proves at `type_`, as it reduces, comes to, taken apart ahead of the match on it: inside its arm the proof is known to be `refl()` of a value that holds the variable, and no step would solve it. None where the match says as much by itself, or `proof` proves no equation. `closes` says that the match has no arm.
    fn ahead_of(
        context: &mut Context,
        proof: &Term,
        type_: &Term,
        closes: bool,
    ) -> Result<Self, Error> {
        let Some(equated) = Equated::proved_by(context, proof, type_) else {
            return Ok(Self::default());
        };
        let steps = Self::of(context, vec![equated], closes)?;

        Ok(match steps.is_the_match_itself() {
            true => Self::default(),
            false => steps,
        })
    }

    /// Whether nothing is to be written ahead of what the steps stand around.
    pub fn is_empty(&self) -> bool {
        self.taken.is_empty() && !self.standing.iter().any(|equated| equated.made)
    }

    /// Whether a variable is solved.
    pub fn solves(&self) -> bool {
        self.taken
            .iter()
            .any(|step| matches!(step, StepTaken::Solves(..)))
    }

    /// Whether they are what the match on the one equation they are of does by itself: its own case solves the variable, or its two sides leave no case.
    fn is_the_match_itself(&self) -> bool {
        match self.taken.front() {
            Some(StepTaken::Solves(_, equated) | StepTaken::Refutes(equated)) => !equated.made,
            _ => false,
        }
    }

    /// `body` at `expected`, beneath these steps where it reads what one says, and by itself where it does not.
    ///
    /// **A match says no more of its index than its arms read.** Two terms are compared as they are written, so a match at an index an author states, `match v | nil() => 0 | cons(_, x, _) => x end` at `v: Vec(k + 1)`, is what the same match in a function of any index comes to only where its arm holds no step, that one having none to write. Whether the arm reads one is asked of it once it is finished: read again without them, it is of `expected` or it is not.
    pub fn where_read(
        self,
        context: &mut Context,
        expected: Term,
        body: Body<'_>,
    ) -> Result<Term, Error> {
        self.or_without(context, expected, body, Finished::read_again)
    }

    /// `body` beneath these steps, at `expected`, or what `without` writes of it as it was finished there, where that is a term with none of them.
    ///
    /// **It is asked apart from the budget**, on what a question may take whose running out answers as a no would ([`DEAD_ARM_ALLOWANCE`]): where that runs out the steps stay, so what an arm costs to read decides which of the two is written. The arm is accepted either way; a match compared with another as it is written may be told from it by the steps. A match inside an arm that is read again is read as it was finished, and writes no step of its own, so an arm beneath many others is read once for each and no more.
    fn or_without(
        self,
        context: &mut Context,
        expected: Term,
        body: Body<'_>,
        without: impl FnOnce(&mut Context, &Finished, Term) -> Result<Option<Term>, Error>,
    ) -> Result<Term, Error> {
        let taken = self.taken.clone();
        let mut finished = None;
        let beneath = self.around(
            context,
            expected.clone(),
            Box::new(|context, expected| {
                let body = body(context, expected)?;
                finished = Some(body.clone());

                Ok(taken_already(context, &taken, body))
            }),
        )?;
        let Some(finished) = finished.filter(|finished| *finished != beneath) else {
            return Ok(beneath);
        };
        // What the arm solved of its holes stands in them, and one still open is read nowhere else.
        let finished = zonk_solved_term_metas(context, &finished);
        if context.any_unsolved([&finished, &expected]) {
            return Ok(beneath);
        }

        let outside = locals_outside_spines(&finished)
            .into_iter()
            .filter(|local| context.assumption(local).is_none())
            .collect();
        let finished = Finished {
            arm: finished,
            solved: solutions(&taken),
            taken,
            outside,
        };
        let read = context.kept_where(
            |context| {
                let read = context.aside(DEAD_ARM_ALLOWANCE, |context| {
                    context.with_oracle(|context| {
                        let read = context
                            .reading_again(|context| without(context, &finished, expected))?;

                        Ok::<_, Error>(read.map(|read| zonk_solved_term_metas(context, &read)))
                    })
                })?;

                Ok::<_, Error>(read.filter(|read| !context.any_unsolved([read])))
            },
            Option::is_some,
        );

        // Refused, whatever for, it is no term without the steps, and they stay; and so where it holds a step's own name.
        Ok(match read {
            Ok(Some(read)) => read,
            _ => beneath,
        })
    }

    /// `body` beneath these steps, at `expected`: each is written around the next, and `body` is handed the type it is read at, in a scope where every variable they solve is solved.
    pub fn around(
        mut self,
        context: &mut Context,
        expected: Term,
        body: Body<'_>,
    ) -> Result<Term, Error> {
        match self.taken.pop_front() {
            None => moved(context, (self.standing, self.followed), 0, expected, body),
            Some(StepTaken::Solves(name, equated)) => equated.matched(
                context,
                &name,
                expected,
                Box::new(move |context, expected| self.around(context, expected, body)),
            ),
            Some(StepTaken::Opens(opened)) => opened.matched(
                context,
                expected,
                Box::new(move |context, expected| self.around(context, expected, body)),
            ),
            Some(StepTaken::Refutes(equated)) => {
                let stated = equated.stated(context);
                let term = embed(&equated.proof);
                let mode = Mode::Check(Expectation::own(expected));

                absurd(context, equated.proof, stated, mode, &term).map(|(closed, _)| closed)
            }
        }
    }
}

/// What `steps` solve, in their order: a variable to a term, and a record to the literal of its fields.
fn solutions(steps: &VecDeque<StepTaken>) -> Vec<(Term, Free)> {
    steps
        .iter()
        .filter_map(|step| match step {
            StepTaken::Opens(opened) => Some(opened.solved()),
            StepTaken::Solves(name, equated) => Some((*name, equated.solved_to(name).clone())),
            StepTaken::Refutes(_) => None,
        })
        .map(|(name, value)| (value, name))
        .collect()
}

/// An arm finished beneath steps, to be read again without them.
struct Finished {
    arm: Term,
    /// The steps it was finished beneath.
    taken: VecDeque<StepTaken>,
    /// Each term a step solves a variable to, with the variable.
    solved: Vec<(Term, Free)>,
    /// The names in it that the steps bring in, which nothing without them holds.
    outside: BTreeSet<Free>,
}

impl Finished {
    /// The arm at `expected`, as it was finished or as its author left it: `None` where it is a term neither way, or another one ([`Finished::is`]).
    ///
    /// **What a step says in it is asked for again.** What elaboration wrote where its author may leave it unsaid ([`Visitor::unsaid`](curios_core::Visitor::unsaid)), the length `length(r)` is asked at, the type of `let s = r` or the goal of a match, is said as the steps have it, `k + 1` for a payload of a `Vec(k + 2)`, where the arm by itself has the case's own `j`. So an arm that holds such a part is read once more with each left out ([`embed_unsaid`]).
    fn read_again(
        context: &mut Context,
        finished: &Self,
        expected: Term,
    ) -> Result<Option<Term>, Error> {
        let as_finished = embed_unplaced(&finished.arm);
        let as_left = embed_unsaid(&finished.arm, &mut AsLeft { context, finished });
        let is_another = as_left != as_finished;
        for again in iter::once(as_finished).chain(is_another.then_some(as_left)) {
            if !finished.stands(&again) {
                continue;
            }
            let read = context.kept_where(
                |context| {
                    let read = check(context, &again, expected.clone())?;
                    let read = zonk_solved_term_metas(context, &read);
                    let stands = !context.any_unsolved([&read]) && finished.is(context, &read);

                    Ok::<_, Error>(stands.then_some(read))
                },
                Option::is_some,
            );
            // Refused, whatever for, it is no term so.
            if let Ok(Some(read)) = read {
                return Ok(Some(read));
            }
        }

        Ok(None)
    }

    /// Whether `read` is the arm it was read from, every step's solution in force.
    ///
    /// **An arm of the goal need not be.** A definition may forget an argument: `Slot((0, 2))` and `Slot((0, 7))` are both `Nat` where `Slot` answers by the first alone. So `told(@(0, 2), make((0, 7), 0))` with its hidden argument asked for again is of the same type and answers seven for two.
    fn is(&self, context: &mut Context, read: &Term) -> bool {
        *read == self.arm
            || context.with_frame(|context| {
                for step in &self.taken {
                    step.put_in_force(context);
                }

                one_once_joined(context, read, &self.arm, false) == Ok(true)
            })
    }

    /// Whether `term` names what a step brings in, or holds what one solves a variable to.
    fn says_a_step(&self, term: &Term) -> bool {
        term.mentions()
            .locals()
            .any(|local| self.outside.contains(local))
            || abstract_occurrences(term, &self.solved) != *term
    }

    /// Whether `again` names nothing the steps bring in.
    fn stands(&self, again: &Lowered) -> bool {
        !again
            .mentions()
            .locals()
            .any(|local| self.outside.contains(local))
    }
}

/// A finished arm as its author left it: what a step said in it is out.
struct AsLeft<'f, 'c, 'l> {
    context: &'c mut Context<'l>,
    finished: &'f Finished,
}

impl Unsaid for AsLeft<'_, '_, '_> {
    fn leaves_out(&self, part: &Term) -> bool {
        self.finished.says_a_step(part)
    }

    fn parameter_marks(&self, family: &Global) -> Vec<Plicity> {
        let of_family = self
            .context
            .induct_decl(family)
            .map(|declaration| declaration.arity().marks());
        let marks = of_family.or_else(|| {
            self.context
                .struct_decl(family)
                .map(|declaration| declaration.arity.marks())
        });

        marks.expect("a finished type is of a declared family or structure")
    }

    fn field_marks(&self, structure: &Global) -> Vec<Plicity> {
        self.context
            .struct_decl(structure)
            .expect("a finished literal is of a declared structure")
            .fields()
            .marks()
    }

    fn hole(&mut self) -> Lowered {
        Lowered::hole(self.context.mint_metavar())
    }
}

/// What steps stand around: handed the type it is read at, in the scope the steps leave.
pub type Body<'b> = Box<dyn FnOnce(&mut Context, Term) -> Result<Term, Error> + 'b>;

impl Equated {
    /// `body` in the one arm of the match on this equation, whose case solves `solved`: the arm's own variable stands for it, and is told as it. Nobody wrote the match, so the goal is read in it as it stood, by the names its author gave it, each bound there to what it is solved to.
    fn matched(
        &self,
        context: &mut Context,
        solved: &Free,
        expected: Term,
        body: Body<'_>,
    ) -> Result<Term, Error> {
        if !matches!(&*self.proof, Subterm::Var(_)) {
            return self.handed_its_proof(context, solved, expected, body);
        }
        let split = self.resolved(context, expected.clone())?;
        let itself = Term::free_var(solved);
        let label = context.fresh(solved.hint());

        in_its_one_arm(
            context,
            split,
            label,
            Box::new(move |context, _| {
                context.hand(label, itself);

                body(context, expected)
            }),
        )
    }

    /// [`Equated::matched`], as the body of a function its proof is handed to:
    ///
    /// ```text
    /// ((held: Eq()(k, m)) => let answer: T = match held | refl() => body end; answer)(proof)
    /// ```
    ///
    /// **A variable's case is recorded of nothing.** An arm of a match on the proof as it is computed would hold an equation keyed at it, which no reader asks, any two proofs being one, and to which every form reduction stops at beneath is put: of matches one in the arm of another, each with a step, each would pay for all those around it.
    fn handed_its_proof(
        &self,
        context: &mut Context,
        solved: &Free,
        expected: Term,
        body: Body<'_>,
    ) -> Result<Term, Error> {
        let stated = self.stated(context);
        let held = context.fresh(None);
        let matched = context.with_frame(|context| {
            context.assume(&held, &stated);
            context.hand(held, self.proof.clone());
            let handed = Self {
                proof: Term::free_var(&held),
                ..self.clone()
            };

            handed.matched(context, solved, expected.clone(), body)
        })?;

        Ok(Term::apply(
            Term::func([(held, stated)], stating(context, expected, matched)),
            [self.proof.clone()],
        ))
    }

    /// The match on this equation at `expected`, before its arm is read.
    fn resolved(&self, context: &mut Context, expected: Term) -> Result<NominalSplit, Error> {
        let stated = self.stated(context);
        let type_ = reduce_with(context, &stated)?;
        let scrutinee = Scrutinee {
            stands: self.proof.clone(),
            subject: self.proof.clone(),
            term: self.proof.clone(),
            written: stated,
            type_,
            uncovered: false,
            kept: None,
            told: Vec::new(),
        };
        let goal = Lowered::hole(context.mint_metavar());
        let mode = Mode::Check(Expectation::own(expected));

        NominalSplit::resolve(context, scrutinee, &goal, &mode, false)
    }

    /// The same equation, its right side its left:
    ///
    /// ```text
    /// ((x: C, e: Eq()(a, x)) => let answer: Eq()(x, a) = match e | refl() => Eq/refl() end; answer)(b, proof)
    /// ```
    fn turned(&self, context: &mut Context) -> Self {
        let [a, b] = &self.sides;
        let at = (&self.universes, &self.carrier);
        let [any, held] = [(); 2].map(|()| context.fresh(None));
        let any_term = Term::free_var(&any);
        let held_at = Self::stating_at(context, at, [a, &any_term]);
        let answered = Self::stating_at(context, at, [&any_term, a]);
        let reflexive = Self::reflexive_at(context, at, a);
        let matched = Self::matched_reflexive(
            context,
            Term::free_var(&held),
            (answered.clone(), held_at.clone()),
            reflexive,
        );

        Self {
            proof: Term::apply(
                Term::func(
                    vec![(any, self.carrier.clone()), (held, held_at)],
                    stating(context, answered, matched),
                ),
                [b.clone(), self.proof.clone()],
            ),
            universes: self.universes.clone(),
            carrier: self.carrier.clone(),
            sides: [b.clone(), a.clone()],
            made: true,
        }
    }

    /// Whether it is the equation of an index that is a variable of `followed` ([`followed`]), which `goal` names. Left standing, its other side holds the variable, so nothing solves it.
    fn moves(&self, context: &Context, goal: &Term, followed: &[Free]) -> bool {
        variable(&self.sides[0]).is_some_and(|name| {
            followed.contains(&name) && arm_spelling(context, goal).mentions_free(&name)
        })
    }

    /// The match on this equation written as the body of a function of the variable that is its left side, or `None` where `goal` is no type with another in its place.
    fn moving(&self, context: &mut Context, goal: &Term) -> Result<Option<NominalSplit>, Error> {
        let split = self
            .turned(context)
            .resolved(context, goal.clone())?
            .moving_its_variable(context)?;

        Ok(split.convoy.is_some().then_some(split))
    }
}

/// `arm`, of a match nobody wrote, its variable without a name where the arm does not read it, as an author leaves it: a report shows `refl(@_)`.
fn named_where_read(context: &mut Context, (tag, arm): (Atom, InductArm)) -> (Atom, InductArm) {
    if arm.body().uses(0) {
        return (tag, arm);
    }
    let nobody = context.fresh(None);
    let body = arm.open(&[&Term::free_var(&nobody)]);
    let body = Scope::close(Many(1), &[&nobody], body);

    (tag, InductArm::new(body, arm.plicities().to_vec()))
}

/// The match `split` on an equation, `body` in its one arm under `label`, the arm's own variable.
fn in_its_one_arm(
    context: &mut Context,
    split: NominalSplit,
    label: Free,
    body: Body<'_>,
) -> Result<Term, Error> {
    let payload = split.payload(context, &refl())?;
    let arm = split.arm(context, &refl(), payload, &[label], false, body)?;
    let arm = named_where_read(context, arm);
    let term = embed(&split.stands);

    split
        .rebuild(context, vec![arm], None, false, &term)
        .map(|(matched, _)| matched)
}

/// `body` beneath a match on each equation of `standing`, from the one at `place`, that moves its goal ([`followed`]): `h: P(g(n))` answers `P(n)` where the case says that `n` is `g(n)`, which solves nothing. The case is held to what it is all the while, so each equation is moved along once.
fn moved(
    context: &mut Context,
    (standing, followed): (Vec<Equated>, Vec<Free>),
    place: usize,
    expected: Term,
    body: Body<'_>,
) -> Result<Term, Error> {
    for place in place..standing.len() {
        if !standing[place].moves(context, &expected, &followed) {
            continue;
        }
        if let Some(split) = standing[place].moving(context, &expected)? {
            let label = context.fresh(None);

            return in_its_one_arm(
                context,
                split,
                label,
                Box::new(move |context, expected| {
                    moved(context, (standing, followed), place + 1, expected, body)
                }),
            );
        }
    }

    beneath(context, standing, expected, body)
}

impl RecordOpened {
    /// `body` in the arm where the record is the literal of its fields: a function of the fields and of the equation of the two, of the record's own reads.
    fn matched(self, context: &mut Context, expected: Term, body: Body<'_>) -> Result<Term, Error> {
        let Self {
            fields,
            reads,
            whole,
            by,
        } = self;
        let record = variable(&by.sides[1]).expect("a record is opened by its variable");
        let stated = by.stated(context);
        let itself = Equated::reflexive_at(context, (&by.universes, &by.carrier), &by.sides[1]);
        let matched = context.with_frame(|context| {
            for ((field, type_), read) in fields.iter().zip(&reads) {
                context.assume(field, type_);
                context.hand(*field, read.clone());
            }
            context.assume(&whole, &stated);
            context.hand(whole, itself.clone());

            by.matched(context, &record, expected.clone(), body)
        })?;
        let parameters = fields.into_iter().chain([(whole, stated)]);

        Ok(Term::apply(
            Term::func(parameters, stating(context, expected, matched)),
            reads.into_iter().chain([itself]),
        ))
    }
}

/// What a match stands for beneath what is written ahead of it: handed its scrutinee as it is read there, and its goal.
pub type Beneath<'b> = Box<dyn FnOnce(&mut Context, Scrutinee, Term) -> Result<Term, Error> + 'b>;

/// `body` beneath what the equation `proof` proves at `stated` comes to, at `goal`, or `None` where that solves no variable.
pub fn beneath_equation(
    context: &mut Context,
    proof: &Term,
    stated: &Term,
    goal: &Term,
    body: Body<'_>,
) -> Result<Option<Term>, Error> {
    let stated = reduce_with(context, stated)?;
    let Some(equated) = Equated::proved_by(context, proof, &stated) else {
        return Ok(None);
    };
    let steps = Steps::of(context, vec![equated], false)?;
    if !steps.solves() {
        return Ok(None);
    }

    steps.around(context, goal.clone(), body).map(Some)
}

/// What it says of the variables in scope that `left` and `right`, each the values of `telescope`'s entries in their order, are one: what each variable it solves is, as one substitution, or `None` where the two are of two cases. Nothing is written.
///
/// The two are equated as one tuple each, so an entry whose type names an earlier one is read as any part is.
pub fn solutions_of(
    context: &mut Context,
    telescope: Telescope<()>,
    left: Vec<Term>,
    right: Vec<Term>,
) -> Result<Option<Vec<(Free, Term)>>, Error> {
    context.with_frame(|context| {
        let carrier = Term::tuple_type(entries(context, telescope));
        let sides = [Term::tuple(left), Term::tuple(right)];
        let held = context.fresh(None);
        let equated = Equated::of(context, &carrier, sides, |_, _| Term::free_var(&held))?;
        let Some(equated) = equated else {
            return Ok(Some(Vec::new()));
        };
        let stated = equated.stated(context);
        context.assume(&held, &stated);

        let mut solutions = Vec::<(Free, Term)>::new();
        for step in Steps::of(context, vec![equated], true)?.taken {
            let (name, value) = match step {
                StepTaken::Solves(name, equated) => (name, equated.solved_to(&name).clone()),
                StepTaken::Opens(opened) => opened.solved(),
                StepTaken::Refutes(_) => return Ok(None),
            };
            let solved = [(name, value.substitute(&solutions))];
            for (_, earlier) in &mut solutions {
                *earlier = earlier.substitute(&solved);
            }
            solutions.extend(solved);
        }

        Ok(Some(solutions))
    })
}

/// Stand where the match on `proof`, at `type_` as it reduces, stands beneath the steps written ahead of it: what they solve is solved, for a report's writer, which walks the match and is shown none of the steps' own names.
pub fn stand_beneath_steps(context: &mut Context, proof: &Term, type_: &Term) -> Result<(), Error> {
    for step in Steps::ahead_of(context, proof, type_, false)?.taken {
        step.put_in_force(context);
    }

    Ok(())
}

impl WrittenAhead {
    /// Whether a variable is solved ahead of the match.
    pub fn solves(&self) -> bool {
        match self {
            Self::Steps(steps) => steps.solves(),
            Self::Handed(_) => false,
        }
    }

    /// `matched`, a match on `scrutinee` at `expected`, beneath this.
    pub fn around(
        self,
        context: &mut Context,
        scrutinee: Scrutinee,
        expected: Term,
        matched: Beneath<'_>,
    ) -> Result<Term, Error> {
        match self {
            Self::Steps(steps) => {
                let whole = scrutinee.clone();

                steps.or_without(
                    context,
                    expected,
                    Box::new(|context, expected| {
                        let scrutinee = scrutinee.read_again(context)?;

                        matched(context, scrutinee, expected)
                    }),
                    |context, finished, expected| match finished.outside.is_empty() {
                        true => {
                            matched_without_steps(context, whole, &finished.arm, expected).map(Some)
                        }
                        false => Ok(None),
                    },
                )
            }
            Self::Handed(handed) => {
                let Handed {
                    parameters,
                    arguments,
                    held,
                    is_proof,
                } = *handed;
                let [over_value, value] = over_its_value(context, &expected, &scrutinee.term);
                let body = context.with_frame(|context| {
                    for ((name, type_), argument) in parameters.iter().zip(&arguments) {
                        context.assume(name, type_);
                        context.hand(*name, argument.clone());
                    }
                    let goal = match !is_proof && over_value.mentions_term(&value) {
                        true => {
                            let back = taken_back(context, &parameters, &held, &scrutinee.type_)?;

                            goal_at(&over_value, &value, &back)
                        }
                        false => expected,
                    };
                    let written = matched(context, held, goal.clone())?;

                    Ok::<_, Error>(stating(context, goal, written))
                })?;

                Ok(Term::apply(Term::func(parameters, body), arguments))
            }
        }
    }
}

/// `body`, finished beneath `steps`, without the match it is where one of them matched on that proof: in that arm the proof is `refl()` already and every variable the match solves is solved, so its own arm says all it does. Its case's payload is what both sides are.
fn taken_already(context: &Context, steps: &VecDeque<StepTaken>, body: Term) -> Term {
    let Subterm::Match(Match {
        head,
        cases:
            Cases::Induct {
                family,
                cases,
                default: None,
                stated: Some(stated),
            },
        ..
    }) = &*body
    else {
        return body;
    };
    let ([(_, arm)], Subterm::InductType(InductType { indices, .. })) =
        (cases.as_slice(), &**stated)
    else {
        return body;
    };
    let is_taken = steps
        .iter()
        .any(|step| matches!(step, StepTaken::Solves(_, equated) if equated.proof == *head));
    if !is_taken || *family != equality(context) {
        return body;
    }

    arm.open(&vec![&indices[0]; arm.arity()])
}

/// The match `finished` on the equation `scrutinee` proves, elaborated beneath steps, as it is written with none: by itself, or as the body of a function of the equation's right side where `expected` names that ([`NominalSplit::written_as_a_function`]).
fn matched_without_steps(
    context: &mut Context,
    scrutinee: Scrutinee,
    finished: &Term,
    expected: Term,
) -> Result<Term, Error> {
    let arm = match &**finished {
        Subterm::Match(Match {
            cases:
                Cases::Induct {
                    family,
                    cases,
                    default: None,
                    ..
                },
            ..
        }) if *family == equality(context)
            && let [(_, arm)] = cases.as_slice() =>
        {
            Some(arm.clone())
        }
        _ => None,
    };
    let goal = Lowered::hole(context.mint_metavar());
    let mode = Mode::Check(Expectation::own(expected.clone()));
    let split = NominalSplit::resolve(context, scrutinee, &goal, &mode, false)?
        .written_as_a_function(context)?;
    let Some(arm) = arm.filter(|_| split.convoy.is_some()) else {
        return check(context, &embed_unplaced(finished), expected);
    };
    let label = context.fresh(None);
    let itself = Term::free_var(&label);
    let body = arm.open(&vec![&itself; arm.arity()]);

    in_its_one_arm(
        context,
        split,
        label,
        Box::new(move |context, expected| check(context, &embed_unplaced(&body), expected)),
    )
}

/// `body` with what the equations of `standing` say in scope, and above it a line for each a step made that it reads.
fn beneath(
    context: &mut Context,
    standing: Vec<Equated>,
    expected: Term,
    body: Body<'_>,
) -> Result<Term, Error> {
    let lines = standing
        .into_iter()
        .filter(|equated| equated.made)
        .map(|equated| {
            let (stated, proof) = equated.into_stated(context);

            (context.fresh(None), stated, proof)
        })
        .collect::<Vec<_>>();
    if lines.is_empty() {
        return body(context, expected);
    }
    let written = context.with_frame(|context| {
        for (name, stated, proof) in &lines {
            context.define_assuming(name, stated, proof);
        }

        body(context, expected)
    })?;
    let read = names_read(context, &written);
    let lines = lines
        .into_iter()
        .filter(|(name, ..)| read.holds(name))
        .collect::<Vec<_>>();

    Ok(match lines.is_empty() {
        true => written,
        false => Term::let_block(lines, written),
    })
}

/// `held`, what a function of `parameters` matches on, at `type_`, the type of what it is applied to: a match on each equation that is told solves the variable the type of `held` names.
///
/// ```text
/// ((s: Code, held: On(s), e: Eq()(code(h(2)), s)) => match e | refl() => held end)(s, held, e)
/// ```
///
/// **A function, applied where it stands.** The goal it is put in is typed again in each arm, `on(b, w)` for `held`, where nothing in the match on `e` makes `b` the `h(2)` its type is read at. So its body is typed over variables, once, and an arm changes what it is applied to.
fn taken_back(
    context: &mut Context,
    parameters: &[(Free, Term)],
    held: &Scrutinee,
    type_: &Term,
) -> Result<Term, Error> {
    let itself = held.term.clone();
    let back = Steps::of(context, held.told.clone(), false)?.around(
        context,
        type_.clone(),
        Box::new(move |_, _| Ok(itself)),
    )?;
    let body = stating(context, type_.clone(), back);

    Ok(Term::apply(
        Term::func(parameters.to_vec(), body),
        parameters
            .iter()
            .map(|(name, _)| Term::free_var(name))
            .collect::<Vec<_>>(),
    ))
}

/// Which of a family's indices a value handed to a function is told the equations of.
enum Told {
    /// Each by itself, in their order: there may be none.
    Each(BTreeSet<usize>),
    /// All of them as one tuple, the type of one that is told naming another.
    Whole,
}

impl Told {
    fn is_empty(&self) -> bool {
        matches!(self, Self::Each(places) if places.is_empty())
    }

    /// Those of this and of `other`.
    fn and(self, other: Self) -> Self {
        match (self, other) {
            (Self::Each(mut told), Self::Each(others)) => {
                told.extend(others);

                Self::Each(told)
            }
            (Self::Whole, _) | (_, Self::Whole) => Self::Whole,
        }
    }
}

/// The payload of each case `family` may be a value of.
fn payloads_of(context: &Context, family: &InductType) -> Result<Vec<Telescope<Vec<Term>>>, Error> {
    let declaration = context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family");
    let instance = declaration.at(&family.universes);

    declaration
        .constructor_order()
        .map(|tag| {
            instance
                .payload(tag, &family.params)
                .expect("a constructor of a family is one of its cases")
                .map_err(Error::from)
        })
        .collect()
}

/// The indices of `family` that are variables a case would solve to what leads back to them ([`leads_back`]).
///
/// **Handed over, such an index is a variable of the function's own**, which the case solves in its place, and the equation of the two is one a step leaves standing. Matched where it stands, the case would solve it, and whatever reads it in the arm would spend the budget. The arm then knows the value by the function's name for it alone, so what it says of the value itself is lost to it, and it is asked only where a case would tie the circle.
fn tied_by_a_case(context: &mut Context, family: &InductType) -> Result<Told, Error> {
    let mut tied = BTreeSet::new();
    let variables = family
        .indices
        .iter()
        .map(|index| variable(&arm_spelling(context, index)))
        .collect::<Vec<_>>();
    if !variables
        .iter()
        .flatten()
        .any(|name| may_be_led_back_to(context, name))
    {
        return Ok(Told::Each(tied));
    }

    let telescope = context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family")
        .at(&family.universes)
        .indices_at(&family.params)
        .map_err(Error::from)?;
    for payload in payloads_of(context, family)? {
        tied.extend(context.with_frame(|context| {
            let (labels, targets) = open_payload(context, payload);
            let solution =
                solve_case_indices(context, &telescope, &family.indices, &targets, &labels)?;
            let Invert::Solved(solved) = solution else {
                return Ok::<_, Error>(BTreeSet::new());
            };

            Ok(solved
                .solutions
                .iter()
                .filter(|(name, value)| {
                    variables.contains(&Some(*name)) && leads_back(context, name, value)
                })
                .flat_map(|(name, _)| {
                    (0..variables.len()).filter(|place| variables[*place] == Some(*name))
                })
                .collect())
        })?);
    }
    let entries = entries(context, telescope);

    Ok(
        match tied
            .iter()
            .any(|place| is_told_with_another(&entries, *place))
        {
            true => Told::Whole,
            false => Told::Each(tied),
        },
    )
}

/// Whether the type of the index at `place` names another's, or another's names it: no equation tells it by itself.
fn is_told_with_another(entries: &[(Free, Term)], place: usize) -> bool {
    let names = |place: usize, other: usize| entries[place].1.mentions_free(&entries[other].0);

    (0..entries.len()).any(|other| names(place, other) || names(other, place))
}

/// The indices of `family` the certifier leaves standing against those of a case whose arm takes a step of what they say, or whose `goal` one of them moves ([`Equated::moves`]). None where every such arm holds `value`, what is matched and no proof, to its case, and reads them off it.
///
/// **Each case is asked for itself.** Whether an arm records the equation of the value and the case is read once the case's own variables are solved: `mk(m)` names a local, and names none in the arm that solves `m` to `0` ([`Context::records_of`]).
fn said_past_the_certifier(
    context: &mut Context,
    family: &InductType,
    value: Option<&Term>,
    goal: Option<&Term>,
) -> Result<Told, Error> {
    let declaration = context
        .induct_decl(&family.name)
        .expect("a type the scope holds is of a declared family");
    let instance = declaration.at(&family.universes);
    let telescope = instance.indices_at(&family.params).map_err(Error::from)?;
    let cases = payloads_of(context, family)?;
    let entries = entries(context, telescope.clone());

    let (mut said, mut said_whole, mut held_in_all) = (BTreeSet::new(), false, true);
    for payload in cases {
        let (of_case, held) = context.with_frame(|context| {
            let (labels, targets) = open_payload(context, payload);
            let solution =
                solve_case_indices(context, &telescope, &family.indices, &targets, &labels)?;
            let Invert::Solved(solved) = solution else {
                return Ok::<_, Error>((Told::Each(BTreeSet::new()), true));
            };
            context.refine_solved(&solved.solutions);
            let held =
                value.is_some_and(|value| context.records_of(&context.certifier_spelling(value)));

            let mut standing = Vec::new();
            for (place, (index, target)) in family.indices.iter().zip(&targets).enumerate() {
                let sides = [index.clone(), target.clone()];
                if context.any_unsolved(&sides) {
                    continue;
                }
                let one = one_once_joined(context, index, target, false).map_err(|error| {
                    Error::from_reduce(error, |refusal| {
                        Error::reduce_exhausted(index.clone(), refusal)
                    })
                })?;
                if !one {
                    standing.push((place, sides));
                }
            }

            let whole = standing
                .iter()
                .any(|(place, _)| is_told_with_another(&entries, *place));
            let sides = [&family.indices, &targets].map(|indices| Term::tuple(indices.to_vec()));
            let equated = match whole {
                true if context.any_unsolved(&sides) => Vec::new(),
                true => vec![(None, Term::tuple_type(entries.clone()), sides)],
                false => standing
                    .into_iter()
                    .map(|(place, sides)| (Some(place), entries[place].1.clone(), sides))
                    .collect(),
            };
            let (mut told, mut equations) = (BTreeSet::new(), Vec::new());
            for (place, type_, sides) in equated {
                let proof = context.fresh(None);
                let equation = Equated::of(context, &type_, sides, |_, _| Term::free_var(&proof))?;
                if let Some(equation) = equation {
                    told.extend(place);
                    equations.push(equation);
                }
            }

            let steps = Steps::of(context, equations, false)?;
            let followed = followed(context, &family.indices, &targets);
            let is_moved = goal.is_some_and(|goal| {
                steps
                    .standing
                    .iter()
                    .any(|equated| equated.moves(context, goal, &followed))
            });

            Ok(match steps.taken.is_empty() && !is_moved {
                true => (Told::Each(BTreeSet::new()), true),
                false if whole => (Told::Whole, held),
                false => (Told::Each(told), held),
            })
        })?;
        held_in_all &= held;
        match of_case {
            Told::Each(places) => said.extend(places),
            Told::Whole => said_whole = true,
        }
    }

    Ok(match (held_in_all, said_whole) {
        (true, _) => Told::Each(BTreeSet::new()),
        (false, true) => Told::Whole,
        (false, false) => Told::Each(said),
    })
}

impl Scrutinee {
    /// What is written ahead of the match on this scrutinee, or `None` where its arms are told all there is. `closes` says that the match has no arm, and `goal` is the type expected of it, where one is.
    pub fn ahead(
        &self,
        context: &mut Context,
        closes: bool,
        goal: Option<&Term>,
    ) -> Result<Option<WrittenAhead>, Error> {
        let steps = Steps::ahead_of(context, &self.stands, &self.type_, closes)?;
        if !steps.is_empty() {
            return Ok(Some(WrittenAhead::Steps(steps)));
        }

        Ok(self
            .handed(context, goal)?
            .map(|handed| WrittenAhead::Handed(Box::new(handed))))
    }

    /// The function a match on this scrutinee is the body of, where no arm holds it to its case and what a case says of its indices comes to a step, or moves the goal. An equation is none: what it says is taken apart ahead of its match.
    fn handed(&self, context: &mut Context, goal: Option<&Term>) -> Result<Option<Handed>, Error> {
        let Subterm::InductType(family) = &*self.type_ else {
            return Ok(None);
        };
        if family.indices.is_empty() || family.name == equality(context) {
            return Ok(None);
        }
        // A family nobody declared, and one whose cases are not for this reader, are refused where the match is resolved.
        let Some(declaration) = context.induct_decl(&family.name) else {
            return Ok(None);
        };
        let representation = declaration.rep_public();
        if context.closed_representation(&family.name, representation) {
            return Ok(None);
        }
        let is_proof = is_prop(context, &self.type_)?;
        let tied = tied_by_a_case(context, family)?;
        if !is_proof
            && tied.is_empty()
            && (self.is_held_in_every_case(context, family) || self.is_read(context)?)
        {
            return Ok(None);
        }
        // Handed over, a value is held to its case by no arm.
        let value = (!is_proof && tied.is_empty()).then_some(&self.stands);
        let told = said_past_the_certifier(context, family, value, goal)?.and(tied);
        if told.is_empty() {
            return Ok(None);
        }
        let telescope = context
            .induct_decl(&family.name)
            .expect("the family was found declared")
            .at(&family.universes)
            .indices_at(&family.params)
            .map_err(Error::from)?;
        let entries = entries(context, telescope);

        let mut indices = family.indices.clone();
        // What each equation is of: its type, the index, and the variable that stands for it.
        let mut equated = Vec::new();
        let (mut parameters, mut arguments) = (Vec::new(), Vec::new());
        match told {
            Told::Whole => {
                indices = entries
                    .iter()
                    .map(|(side, _)| Term::free_var(side))
                    .collect();
                equated.push((
                    Term::tuple_type(entries.clone()),
                    [&family.indices, &indices].map(|indices| Term::tuple(indices.to_vec())),
                ));
                arguments.extend(family.indices.iter().cloned());
                parameters.extend(entries);
            }
            Told::Each(places) => {
                for place in places {
                    // No index's type names one that is told by itself.
                    let type_ = entries[place].1.clone();
                    let side = context.fresh(None);
                    let index = mem::replace(&mut indices[place], Term::free_var(&side));
                    equated.push((type_.clone(), [index.clone(), Term::free_var(&side)]));
                    arguments.push(index);
                    parameters.push((side, type_));
                }
            }
        }
        let (mut equations, mut proofs) = (Vec::new(), Vec::new());
        for (type_, sides) in equated {
            let proof = context.fresh(None);
            let [index, _] = &sides;
            let index = index.clone();
            let equation = Equated::of(context, &type_, sides, |_, _| Term::free_var(&proof))?;
            let Some(equation) = equation else {
                return Ok(None);
            };
            proofs.push(Equated::reflexive_at(
                context,
                (&equation.universes, &type_),
                &index,
            ));
            equations.push((proof, equation));
        }
        let held = context.fresh(None);
        let type_ = Term::induct_type_at(
            family.name,
            family.universes.clone(),
            family.params.clone(),
            indices,
        );
        parameters.push((held, type_.clone()));
        arguments.push(self.stands.clone());
        parameters.extend(
            equations
                .iter()
                .map(|(proof, equated)| (*proof, equated.stated(context))),
        );
        arguments.extend(proofs);
        let held = Term::free_var(&held);

        Ok(Some(Handed {
            parameters,
            arguments,
            held: Self {
                term: held.clone(),
                stands: held.clone(),
                subject: held,
                written: type_.clone(),
                type_,
                uncovered: self.uncovered,
                kept: None,
                told: equations.into_iter().map(|(_, equated)| equated).collect(),
            },
            is_proof,
        }))
    }

    /// Whether every arm of the match holds the value to its case, whatever the case solves: a value the recording rule reads as one ([`Context::records_of`]) by a local that no index of `family`, its type, names.
    fn is_held_in_every_case(&self, context: &Context, family: &InductType) -> bool {
        let value = context.certifier_spelling(&self.stands);
        let indices = family
            .indices
            .iter()
            .map(|index| context.certifier_spelling(index))
            .collect::<Vec<_>>();

        context.records_of(&value)
            && value
                .mentions()
                .locals()
                .any(|local| !indices.iter().any(|index| index.mentions_free(local)))
    }

    /// The scrutinee as it is read where steps ahead of its match have solved what its type names.
    fn read_again(self, context: &mut Context) -> Result<Self, Error> {
        Ok(Self {
            type_: reduce_with(context, &self.written)?,
            ..self
        })
    }
}
