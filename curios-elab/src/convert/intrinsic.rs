//! Congruence for intrinsic operations.
//!
//! Two intrinsics are equal when they are the same operation applied to convertible operands. That is a congruence rule rather than a computation rule — the computation already happened, since both sides arrived reduced and a foldable operation would have folded. Where an unsolved metavariable holds a side stuck it has not, and the rule is one way for the two to be equal, asked as [`Convert::convert_stuck_intrinsic`] asks it.
//!
//! The rule is stated *generically* rather than as one arm per operation, and once for both checkers: `curios-rules`'s `convert_intrinsics` decides a pair by its constructors and reads the congruence off the traversal that defines an intrinsic's operands. A hand-written pair match over a roster of upwards of a hundred entries is a list whose omissions are silent — `convert` short-circuits on syntactic identity before reaching here, so a missing arm only surfaces on two spellings that are convertible without being identical, as a *hard mismatch* rather than a postponement. What this module keeps is the elaborator's own part: its preparation, how two runs are taken apart at their ends, and its discharge.

use {
    super::{Beside, Convert, Outcome as Compared, Settled, convert_under},
    crate::{Context, zonk_solved_term_metas},
    curios_core::{
        Build, Cost, Free, Global, Hearing, Intrinsic, Member, ReduceError, Reducer, Sequence,
        Subterm, Term, Universes,
    },
    curios_num::Natural,
    curios_rules::{By, IntrinsicDriver, Obligation, Outcome, convert_intrinsics},
    std::{rc::Rc, slice},
};

/// What one pair of operands comes to, asked on its own with nothing it would solve kept ([`Convert::operand_asked`]).
enum Asked {
    /// The two convert as they stand.
    Stands,
    /// They convert by solving something, or wait.
    Waits,
    /// They are apart.
    Apart(Option<Beside>),
}

impl Convert {
    /// Whether `this` and `that` are the same intrinsic operation on convertible operands, as far as the elaborator decides now — `curios-rules`'s `convert_intrinsics`, the certifier's chain too, discharged the elaborator's way: a residual and what is left of a pair join the queue, and the levels compare by the elaborator's rule, which may constrain them.
    ///
    /// **What an operation's operands would solve is a choice.** `<=` gives its operands back no more than a definition gives its arguments, and a rule may have rewritten one side before the two meet: `x <= 63` against `?a + 1 <= ?b` is `x < 64` against `?a < ?b`, and `?b` is no `63`. So a pair one of whose operands would solve something waits whole ([`Settled::Waits`]), for the term that awaits it to ask what its calls agree on ([`Convert::agree_at_a_step`]) and, where none do, for whatever it solves. What has one answer stands where the pair is first met: a residual, the parts of two sequences that open with a generator, and a type former's operands.
    pub fn convert_intrinsic(
        &mut self,
        context: &mut Context,
        this: Intrinsic,
        that: Intrinsic,
    ) -> Result<Settled, ReduceError> {
        let former = this.is_type_former();
        let read = self.read_intrinsics(context, this, that)?;

        self.settle_intrinsics(context, former, read)
    }

    /// What the shared chain reads of two operations, for [`Convert::settle_intrinsics`] to act on. It solves nothing, and what a split makes of the pair joins the queue.
    pub fn read_intrinsics(
        &mut self,
        context: &mut Context,
        this: Intrinsic,
        that: Intrinsic,
    ) -> Result<Outcome, ReduceError> {
        convert_intrinsics(&mut Elaborating { cmp: self, context }, this, that)
    }

    /// Act on what was `read` of two operations, of type formers where `former` says so ([`Convert::convert_intrinsic`]).
    pub fn settle_intrinsics(
        &mut self,
        context: &mut Context,
        former: bool,
        read: Outcome,
    ) -> Result<Settled, ReduceError> {
        // What a choice solves is kept where a completing term seeks whatever the pair solves, and nowhere else.
        let kept = context.seeks_solution();

        Ok(Settled::Decided(match read {
            Outcome::Equal => true,
            Outcome::Unequal => false,
            Outcome::Residual(this, that) => {
                self.enqueue(By::Lookup, this, that);
                true
            }
            Outcome::Congruence(None) => false,
            Outcome::Congruence(Some(operands)) => {
                if !kept && !former {
                    return self.compare_operands(context, operands);
                }
                self.enqueue_all(operands);
                true
            }
            Outcome::Heads(parts) => {
                self.enqueue_all(parts);
                true
            }
            Outcome::Joined(parts) => {
                if !kept {
                    return self.compare_joined(context, parts);
                }
                self.enqueue_all(parts);
                true
            }
        }))
    }

    fn enqueue_all(&mut self, obligations: impl IntoIterator<Item = Obligation>) {
        for Obligation { by, this, that } in obligations {
            self.enqueue(by, this, that);
        }
    }

    /// The operands of two applications of one operation, nothing they would solve kept: the pair holds where each two convert as they stand, is apart where two are, and otherwise waits.
    ///
    /// Where an agreement is sought the pair waits at once: its steps have compared the operands as the program writes them, and what a rule has made of them is no call.
    ///
    /// Two with nothing unsolved are decided for good, so they are asked first, and a pair they refuse is refused though others wait. Of the rest, the first that waits ends it: what it would solve is not there for the next to read, so each asked after it would be asked in full at every level of a nest.
    fn compare_operands(
        &mut self,
        context: &mut Context,
        operands: Vec<Obligation>,
    ) -> Result<Settled, ReduceError> {
        let (open, closed): (Vec<_>, Vec<_>) = operands
            .into_iter()
            .partition(|operand| context.any_unsolved([&operand.this, &operand.that]));
        if open.is_empty() {
            self.enqueue_all(closed);
            return Ok(Settled::Decided(true));
        }
        if context.seeks_agreement() {
            return Ok(Settled::Waits);
        }

        for operand in closed.iter().chain(&open) {
            match self.operand_asked(context, operand)? {
                Asked::Stands => {}
                Asked::Waits => return Ok(Settled::Waits),
                Asked::Apart(beside) => {
                    self.refused_beside(beside);
                    return Ok(Settled::Decided(false));
                }
            }
        }

        Ok(Settled::Decided(true))
    }

    /// What two concatenations open with, and what follows it. Where nothing is unsolved in one of the two pairs, where the first converts as it stands, or where what follows is of one known length on both sides, what is left has one answer: a part both sides share comes off either end. Otherwise where one operand ends and the next begins is a choice, and the pair waits.
    fn compare_joined(
        &mut self,
        context: &mut Context,
        parts: [Obligation; 2],
    ) -> Result<Settled, ReduceError> {
        if !parts
            .iter()
            .all(|part| context.any_unsolved([&part.this, &part.that]))
        {
            self.enqueue_all(parts);
            return Ok(Settled::Decided(true));
        }
        if context.seeks_agreement() {
            return Ok(Settled::Waits);
        }

        let [firsts, rests] = parts;
        if known_len(&rests.this).is_some_and(|length| Some(length) == known_len(&rests.that)) {
            self.enqueue_all([firsts, rests]);
            return Ok(Settled::Decided(true));
        }

        Ok(match self.operand_asked(context, &firsts)? {
            Asked::Stands => {
                self.enqueue_all([rests]);
                Settled::Decided(true)
            }
            Asked::Waits => Settled::Waits,
            Asked::Apart(beside) => {
                self.refused_beside(beside);
                Settled::Decided(false)
            }
        })
    }

    /// One pair of operands, asked in a run of its own that keeps nothing it solves.
    fn operand_asked(
        &self,
        context: &mut Context,
        Obligation { by, this, that }: &Obligation,
    ) -> Result<Asked, ReduceError> {
        let committed = context.solutions_committed();
        let (outcome, stands) = context.kept_where(
            |context| {
                let outcome = convert_under(context, &self.binders, &self.pairs, by, this, that)?;
                let solved = context.solutions_committed() != committed;
                // Levels joined on the way to a pair that waits go with what it solved: the two need not be one.
                let stands = !solved && matches!(outcome, Compared::Converts);

                Ok::<_, ReduceError>((outcome, stands))
            },
            |(_, stands)| *stands,
        )?;

        Ok(match outcome {
            Compared::Converts if stands => Asked::Stands,
            Compared::Converts | Compared::Blocked(_) => Asked::Waits,
            Compared::Mismatch(beside) => Asked::Apart(beside),
        })
    }
}

/// The elaborator as the shared chain's driver: its context reduces, and its queue takes the goals two sequences split into.
struct Elaborating<'a, 's> {
    cmp: &'a mut Convert,
    context: &'a mut Context<'s>,
}

impl Reducer for Elaborating<'_, '_> {
    fn member(&self, name: &Global, universes: &Universes) -> Option<Member> {
        self.context.member_at(name, universes)
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::unfold_kept(self.context, term)
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::reduce(self.context, term)
    }

    fn reduce_forced(&mut self, term: Term) -> Result<Term, ReduceError> {
        Reducer::reduce_forced(self.context, term)
    }

    fn spend(&mut self, cost: Cost) -> Result<(), ReduceError> {
        Reducer::spend(self.context, cost)
    }

    fn fresh_binder(&mut self, hint: Option<&str>) -> Free {
        Reducer::fresh_binder(self.context, hint)
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        Reducer::hearing(self.context)
    }

    fn equations_in_force(&self) -> bool {
        Reducer::equations_in_force(self.context)
    }
}

impl IntrinsicDriver for Elaborating<'_, '_> {
    /// **A summand meets its own spelling only once its solved metavariables are substituted.** Every peel pairs by identity, a summand cancelling against a summand, and while the signature holding them is being checked, two occurrences of `a + 1` are two terms: an operator reaches its concept through a witness metavariable of its own, solved to the one witness and not yet spliced. Unprepared, `f(a + 1) + f(c + 1)` against its commutation would share no summand, fall to the positional congruence, and be refused there as `a` against `c` — where the certifier, handed zonked terms, accepts the equation.
    fn prepare(&mut self, intrinsic: Intrinsic) -> Intrinsic {
        let solved = zonk_solved_term_metas(self.context, &Term::intrinsic(intrinsic.clone()));
        match &*solved {
            Subterm::Intrinsic(solved) => solved.clone(),
            _ => intrinsic,
        }
    }

    /// Two sequences nothing comes off the fronts of: taken apart at what both end with ([`taken_at_their_ends`]), and refused where one is shorter than what the other is known to hold.
    fn split_sequences(&mut self, this: &Intrinsic, that: &Intrinsic) -> Option<bool> {
        let (sequence, _) = Sequence::of(this).zip(Sequence::of(that))?;
        let [this, that] = [this, that].map(|run| Term::intrinsic(run.clone()));
        let too_short = |run: &Term, other: &Term| {
            known_len(run).is_some_and(|length| length < least_len(other))
        };
        if too_short(&this, &that) || too_short(&that, &this) {
            return Some(false);
        }
        self.cmp
            .enqueue_all(taken_at_their_ends(&sequence, &this, &that)?);

        Some(true)
    }
}

/// The number of generators `run`, a `Bytes` or a list, denotes where it is read to its end: `None` for anything symbolic-length (a variable, a slice, a metavariable).
fn known_len(run: &Term) -> Option<Natural> {
    let Subterm::Intrinsic(read) = &**run else {
        return None;
    };
    let sequence = Sequence::of(read)?;
    let empty = sequence.empty();
    match sequence.counted(run) {
        Some((length, rest)) => (rest == empty).then_some(length),
        None => (*run == empty).then(Natural::zero),
    }
}

/// The operands of a concatenation.
fn joined(run: &Term) -> Option<&[Term]> {
    match &**run {
        Subterm::Intrinsic(
            Intrinsic::BytesConcat { operands } | Intrinsic::ListConcat { operands, .. },
        ) => Some(operands),
        _ => None,
    }
}

/// The least number of generators `run` holds: those of each part it joins whose length is known.
fn least_len(run: &Term) -> Natural {
    let mut least = Natural::zero();
    for length in joined(run)
        .unwrap_or(slice::from_ref(run))
        .iter()
        .filter_map(known_len)
    {
        least += length;
    }

    least
}

/// How many generators follow the first part of `run` that none is read off, where that is known: `None` for a run read to its end, and where none follow.
fn past_what_stands(sequence: &Sequence, run: &Term) -> Option<Natural> {
    let rest = match sequence.counted(run) {
        Some((_, rest)) => rest,
        None => run.clone(),
    };
    let (_, after) = joined(&rest)?.split_first()?;

    known_len(&sequence.concat(after.to_vec())).filter(|length| !length.is_zero())
}

/// `run` cut ahead of the last `count` of its generators: what stands ahead of them, and they. `None` where that many are not read off its end.
fn cut_ahead_of(sequence: &Sequence, run: &Term, mut count: Natural) -> Option<[Term; 2]> {
    let mut ahead = vec![run.clone()];
    let mut ended = Vec::new();
    while !count.is_zero() {
        let part = ahead.pop()?;
        if let Some(length) = known_len(&part).filter(|length| *length <= count) {
            count = count.monus(&length);
            ended.push(part);
        } else if let Some(operands) = joined(&part) {
            ahead.extend(operands.iter().cloned());
        } else {
            // A literal that holds more than what is left to take is cut.
            let left = usize::try_from(&count).ok()?;
            let [before, after] = match &*part {
                Subterm::Intrinsic(Intrinsic::Bytes(run)) => {
                    let at = run.len().checked_sub(left)?;
                    [run.slice(0, at)?, run.slice(at, run.len())?]
                        .map(|run| Term::intrinsic(Intrinsic::Bytes(run)))
                }
                Subterm::Intrinsic(Intrinsic::List { element, items }) => {
                    let at = items.len().checked_sub(left)?;
                    [items[..at].to_vec().into(), items.from_start(at)].map(|items| {
                        Term::intrinsic(Intrinsic::List {
                            element: element.clone(),
                            items,
                        })
                    })
                }
                _ => return None,
            };
            ahead.push(before);
            ended.push(after);
            break;
        }
    }
    ended.reverse();

    Some([sequence.concat(ahead), sequence.concat(ended)])
}

/// Two runs taken apart at what both end with: the last generators of each, as many on both sides, and what stands ahead of them. `None` where no one cut serves both.
///
/// **Each side is what it is cut into by reduction alone.** A concatenation computes on its first part, so past a part that stands `[..xs, 2, 3]` is `[..[..xs, 2], 3]` by `/std/List/concat/assoc` and by no step, and a metavariable solved to `[..xs, 2]` would make a term the certifier refuses. So a run that stands is cut ahead of all that follows what stands or nowhere, and one read to its end is cut anywhere.
///
/// **No choice is made.** A run is the free monoid on its generators, so the two are one only where both pairs are, whatever is not known of what stands ahead.
fn taken_at_their_ends(sequence: &Sequence, this: &Term, that: &Term) -> Option<[Obligation; 2]> {
    let count = match [this, that].map(|run| past_what_stands(sequence, run)) {
        [Some(count), Some(other)] if count == other => count,
        [Some(count), None] if known_len(that).is_some() => count,
        [None, Some(count)] if known_len(this).is_some() => count,
        _ => return None,
    };
    let [ahead, ended] = cut_ahead_of(sequence, this, count.clone())?;
    let [other_ahead, other_ended] = cut_ahead_of(sequence, that, count)?;
    let goal = |this, that| Obligation {
        by: By::Type(sequence.type_()),
        this,
        that,
    };

    Some([goal(ended, other_ended), goal(ahead, other_ahead)])
}
