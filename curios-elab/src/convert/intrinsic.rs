//! Congruence for intrinsic operations.
//!
//! Two intrinsics are equal when they are the same operation applied to convertible operands. That is a congruence rule rather than a computation rule — the computation already happened, since both sides arrived reduced and a foldable operation would have folded. Where an unsolved metavariable holds a side stuck it has not, and the rule is one way for the two to be equal, asked as [`Convert::convert_stuck_intrinsic`] asks it.
//!
//! The rule is stated *generically* rather than as one arm per operation, and once for both checkers: `curios-analysis`'s `convert_intrinsics` runs the carriers' algebra and reads the congruence off the traversal that defines an intrinsic's operands. A hand-written pair match over a roster of upwards of a hundred entries is a list whose omissions are silent — `convert` short-circuits on syntactic identity before reaching here, so a missing arm only surfaces on two spellings that are convertible without being identical, as a *hard mismatch* rather than a postponement. What this module keeps is the elaborator's own part: its preparation, its packed-literal view, and its discharge.

use {
    super::{
        Beside, Convert, Outcome as Compared, Pairs, Settled, asked_of_atoms_inside, classing,
        convert_under, solved_linearly,
    },
    crate::{Context, Declined, zonk_solved_term_metas},
    curios_algebra::{Cut, split},
    curios_analysis::{
        By, Classes, Congruence, IntrinsicDriver, Obligation, Outcome, Pass, convert_classed,
        convert_intrinsics,
    },
    curios_core::{
        Build, Cost, Free, Global, Hearing, Intrinsic, Member, Produced, ReduceError, Reducer,
        Sequence, Subterm, Term, Universes,
    },
    curios_num::{Binary, Natural},
    curios_tracing::profile,
    std::rc::Rc,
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
    /// Whether `this` and `that` are the same intrinsic operation on convertible operands, as far as the elaborator decides now — `curios-analysis`'s `convert_intrinsics`, the certifier's chain too, discharged the elaborator's way: a residual and what is left of a pair join the queue, and the levels compare by the elaborator's rule, which may constrain them.
    ///
    /// **What an operation's operands would solve is a choice.** `<=` gives its operands back no more than a definition gives its arguments, and a rule may have rewritten one side before the two meet: `x <= 63` against `?a + 1 <= ?b` is `x < 64` against `?a < ?b`, and `?b` is no `63`. So a pair one of whose operands would solve something waits whole ([`Settled::Waits`]), for the term that awaits it to ask what its calls agree on ([`Convert::agree_at_a_step`]) and, where none do, for whatever it solves. What has one answer stands where the pair is first met: a residual, the parts of two sequences that open with a generator, a type former's operands, and an equation linear in one metavariable.
    pub fn convert_intrinsic(
        &mut self,
        context: &mut Context,
        this: Intrinsic,
        that: Intrinsic,
    ) -> Result<Settled, ReduceError> {
        let pass = convert_intrinsics(
            &mut Elaborating { cmp: self, context },
            this.clone(),
            that.clone(),
        )?;
        let outcome = match pass {
            Pass::Settled(outcome) => outcome,
            Pass::Atoms(atoms) => {
                let mut classes = classes(context, &self.pairs, &atoms)?;
                convert_classed(
                    &mut Elaborating { cmp: self, context },
                    this.clone(),
                    that.clone(),
                    &mut classes,
                )?
            }
        };
        // What a choice solves is kept where a completing term seeks whatever the pair solves, and nowhere else.
        let kept = context.seeks_solution();

        Ok(Settled::Decided(match outcome {
            Outcome::Equal => true,
            Outcome::Unequal => false,
            // Operands nothing paired: nothing is enqueued, so no solution is picked by the order the operands stand in. Where that is the end of it, the mismatch it becomes says the operands were not paired.
            Outcome::Unpaired => {
                let converts = self.unsettled(context, this, that)?;
                if !converts {
                    self.declined = Some(Declined::Unpaired);
                }
                converts
            }
            Outcome::Residual(this, that) => {
                self.enqueue(By::Lookup, this, that);
                true
            }
            Outcome::Congruence(Congruence { operands: None }) => {
                self.unsettled(context, this, that)?
            }
            Outcome::Congruence(Congruence {
                operands: Some(operands),
            }) => {
                if !kept && !this.is_type_former() {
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

    /// What two concatenations open with, and what follows it. Where nothing is unsolved in one of the two pairs, or the first converts as it stands, what is left has one answer: a part both sides share comes off either end. Otherwise where one operand ends and the next begins is a choice, and the pair waits.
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
        let mark = context.solution_mark();
        let committed = context.solutions_committed();
        let outcome = convert_under(context, &self.binders, &self.pairs, by, this, that);
        let solved = context.solutions_committed() != committed;
        // Levels joined on the way to a pair that waits go with what it solved: the two need not be one.
        let stands = !solved && matches!(outcome, Ok(Compared::Converts));
        if !stands {
            context.rollback_solutions(mark);
        }
        context.end_solutions(mark);

        Ok(match outcome? {
            Compared::Converts if stands => Asked::Stands,
            Compared::Converts | Compared::Blocked(_) => Asked::Waits,
            Compared::Mismatch(beside) => Asked::Apart(beside),
        })
    }

    /// A pair the chain settled nothing of and handed nothing back for: operands unpaired, or two sides that are not one operation. Where it is an equation linear in its one unsolved metavariable, that metavariable has one solution and is solved to it, and the pair, now without it, is compared again. Otherwise it is a mismatch, which the drain parks rather than reports where either side still holds an unsolved metavariable, since solving one may yet settle it.
    fn unsettled(
        &mut self,
        context: &mut Context,
        this: Intrinsic,
        that: Intrinsic,
    ) -> Result<bool, ReduceError> {
        if !solved_linearly(context, &this, &that)? {
            return Ok(false);
        }
        self.progress = true;

        // Compared again as any pair is, and so read again: the two sides in hand were reduced ahead of the solution and still spell the metavariable, which the chain reads as an atom, of a product it cannot divide back out. `?n * 18` against `504` is solved at `28` and would be refused as `?n * 18` against `504`.
        let by = match this.signature().produced {
            Produced::Fixed(type_) => By::Type(type_),
            Produced::Sort => By::sort(),
        };
        self.converts(context, &by, &Term::intrinsic(this), &Term::intrinsic(that))
    }
}

/// Which of `atoms` are one, as a classing asks the elaborator's conversion ([`asked_of_atoms_inside`]): two atoms are one where they convert with nothing committed, a pair that would need a term metavariable solved staying two atoms, and classes an open level or sort stood between are joined in groups, whole or not at all.
fn classes(context: &mut Context, pairs: &Pairs, atoms: &[Term]) -> Result<Classes, ReduceError> {
    profile!("convert::classes");
    classing(context, atoms, |context, asked| {
        asked_of_atoms_inside(context, pairs, asked)
    })
}

/// The elaborator as the shared chain's driver: its context reduces, and its queue takes the solving views' goals.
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

    /// Solving-side only. The packed-literal view undoes exactly the constant folding that removed the spine spelling from the literal side — `append(0x[], 0x01)` folds to `0x[0x01]`, and no shape congruence relates the folded form to `append(0x[], ?h)` — and the list view pairs what two lists are written to lead with, where the congruence would compare a run of one length with a run of another. The reducer's laws are untouched, and once the goals commit their solutions the two spellings agree by plain reduction, so the certifier needs no matching rule.
    fn solving_view(&mut self, this: &Intrinsic, that: &Intrinsic) -> Option<bool> {
        packed_literal_view(self.cmp, this, that).or_else(|| list_view(self.cmp, this, that))
    }
}

/// Decompose a nonempty (or empty) packed literal against an `append`/`concat` spine, when the spine's segment lengths determine the split. `None` when the pair is not literal-versus-spine or a middle segment's length is unknown — the caller's congruence (and the drain's metavariable parking) keep their own handling. `Some(false)` is a definite structural length clash: segment lengths are fixed by the spine's shape, so no metavariable solution can repair them.
fn packed_literal_view(cmp: &mut Convert, this: &Intrinsic, that: &Intrinsic) -> Option<bool> {
    match (literal_of(this), literal_of(that)) {
        (Some(lit), None) => split_against(cmp, lit, that),
        (None, Some(lit)) => split_against(cmp, lit, this),
        _ => None,
    }
}

fn literal_of(intrinsic: &Intrinsic) -> Option<&Binary> {
    match intrinsic {
        Intrinsic::Bytes(value) => Some(value),
        _ => None,
    }
}

/// The number of atoms `term` denotes where it is read to its end: `None` for anything symbolic-length (a variable, a slice, a metavariable).
fn known_len(term: &Term) -> Option<Natural> {
    let empty = |term: &Term| *term == Sequence::Bytes.empty();
    match Sequence::Bytes.counted(term) {
        Some((length, rest)) => empty(&rest).then_some(length),
        None => empty(term).then(Natural::zero),
    }
}

/// The literal's atoms `lo..hi` as a `Bytes` literal.
fn literal_slice(value: &Binary, lo: usize, hi: usize) -> Term {
    Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(
        value.as_bytes()[lo..hi].to_vec(),
    )))
}

/// The literal's atom at `index` as the element intrinsic an `append` operand carries: a `Byte`.
fn literal_atom(value: &Binary, index: usize) -> Term {
    Term::intrinsic(Intrinsic::Byte(value.as_bytes()[index]))
}

/// Split `lit` against one spine node, enqueuing the aligned sub-goals.
fn split_against(cmp: &mut Convert, lit: &Binary, spine: &Intrinsic) -> Option<bool> {
    let len = lit.len();
    match spine {
        // `append(base, atom) = base ++ [atom]`: the last literal atom pairs with `atom`, the rest with `base`. An empty literal against an always-nonempty `append` is a definite clash.
        Intrinsic::BytesAppend {
            bytes: base,
            element: atom,
        } => {
            if len == 0 {
                return Some(false);
            }
            cmp.enqueue(By::Lookup, base.clone(), literal_slice(lit, 0, len - 1));
            cmp.enqueue(By::Lookup, atom.clone(), literal_atom(lit, len - 1));
            Some(true)
        }
        // `concat` splits at its segments' known lengths, consumed left to right, one trailing unknown-length segment taking the remainder — `curios-algebra`'s `split`. Each segment is related to its range of the literal as the split reaches it, so a split that clashes or abstains has already related the segments before where it stopped.
        Intrinsic::BytesConcat { operands } => {
            let lengths = operands.iter().map(known_len).collect::<Vec<_>>();
            let split = split(&lengths, len);
            for (operand, range) in operands.iter().zip(split.ranges) {
                cmp.enqueue(
                    By::Lookup,
                    operand.clone(),
                    literal_slice(lit, range.start, range.end),
                );
            }
            match split.cut {
                Cut::Whole => Some(true),
                Cut::Clash => Some(false),
                Cut::Undetermined => None,
            }
        }
        _ => None,
    }
}

/// A list as the elements it is written to lead with and the operands that follow them: a literal is all leading, and a concatenation leads with its literal operands up to the first that is none.
struct Led<'a> {
    element: &'a Term,
    leading: Vec<Term>,
    rest: Vec<Term>,
}

impl Led<'_> {
    fn of(intrinsic: &Intrinsic) -> Option<Led<'_>> {
        match intrinsic {
            Intrinsic::List { element, items } => Some(Led {
                element,
                leading: items.to_vec(),
                rest: Vec::new(),
            }),
            Intrinsic::ListConcat { element, operands } => {
                let mut leading = Vec::new();
                let mut rest = Vec::new();

                for operand in operands {
                    match &**operand {
                        Subterm::Intrinsic(Intrinsic::List { items, .. }) if rest.is_empty() => {
                            leading.extend(items.iter().cloned());
                        }
                        _ => rest.push(operand.clone()),
                    }
                }

                Some(Led {
                    element,
                    leading,
                    rest,
                })
            }
            _ => None,
        }
    }

    /// The list's own type, which a remainder is compared at.
    fn type_(&self) -> Term {
        Term::intrinsic(Intrinsic::ListType(self.element.clone()))
    }

    /// What is left once `paired` leading elements are spoken for, as the list it spells: the other leading elements as a literal, then the operands, a lone operand as itself so that a bare metavariable is what the solver meets.
    fn remainder(&self, paired: usize) -> Term {
        let literal = |items: Vec<Term>| {
            Term::intrinsic(Intrinsic::List {
                element: self.element.clone(),
                items: items.into(),
            })
        };
        let leading = self.leading[paired..].to_vec();

        match (leading.is_empty(), self.rest.as_slice()) {
            (true, []) => literal(Vec::new()),
            (true, [only]) => only.clone(),
            (false, []) => literal(leading),
            (true, rest) => Term::intrinsic(Intrinsic::list_concat(
                self.element.clone(),
                rest.iter().cloned(),
            )),
            (false, rest) => Term::intrinsic(Intrinsic::list_concat(
                self.element.clone(),
                [literal(leading)].into_iter().chain(rest.iter().cloned()),
            )),
        }
    }
}

/// Two lists that each lead with written elements, one of them going on past its own: the elements are paired as far as the shorter run goes, and what each side has left is one more goal. `[?h, ..?l]` against `[y, x, ..t]` pairs `?h` with `y` and leaves `?l` against `[x, ..t]`, where the congruence would compare the run `[?h]` with the run `[y, x]` and stop at their lengths.
///
/// A split and no guess, because a list is the free monoid on its elements: two lists that each begin with an element are equal exactly when those elements are and what follows them is. `None` where a side is no list or leads with no element, and where both are literals, which the congruence already compares element by element.
fn list_view(cmp: &mut Convert, this: &Intrinsic, that: &Intrinsic) -> Option<bool> {
    let (this, that) = (Led::of(this)?, Led::of(that)?);
    let paired = this.leading.len().min(that.leading.len());

    if paired == 0 || (this.rest.is_empty() && that.rest.is_empty()) {
        return None;
    }

    for (left, right) in this.leading.iter().zip(&that.leading) {
        cmp.enqueue(By::Type(this.element.clone()), left.clone(), right.clone());
    }
    cmp.enqueue(
        By::Type(this.type_()),
        this.remainder(paired),
        that.remainder(paired),
    );

    Some(true)
}
