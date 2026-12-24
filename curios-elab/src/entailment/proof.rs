//! The proof a certificate stands for, written as the term an author would write, so that elaboration and both checkers judge it as they judge written code.
//!
//! **A certificate is a sum of facts, checked by a theorem.** Each fact enters as a bound `left <= right` — a strict fact as its successor, a bound that fails as the one `le_of_not` gives, an equation as its two bounds — weighed by its multiplier, and the proof is `/std/Int/linear`'s `whole` applied to them and to the goal ([`proved`]): its check, `True/qed()`, holds where the facts' sum, each weighed, leaves the goal's difference a constant no less than nought, which each checker decides by computing it, and its type takes each fact's proof in turn to the goal's bound. So a proof is the size of its facts: the sum is the theorem's to take, by computation, and no step of it is written.
//!
//! **The proof is written over variables, and each term of the program once.** The facts' sides and the goal's are read as polynomials over places ([`Places`]), as the search read them ([`Fact::read`]), each atom the first of its class, so two spellings of one atom are one place, and each atom is put for a variable, which is the environment's leaf at its place. Each fact's proof is a variable too, at the bound between that fact's readings at its own carrier, and the theorem's result is stated at the bound between the goal's readings; the proof is the function of the variables applied once to the atoms and the facts' proofs. A side written where it stands would hold whatever it holds: a reduct of any size, or a call holding a proof of its own, such as `log2(n / 2)`'s of `0 < n / 2`, itself a written proof. What is left to conversion is computation over the variables, the polynomials denoted, the literals folded and each natural widened, and, the leaves and proofs put back, each fact's proof one with the bound between its readings and the goal's readings one with the bound as stated, each atom one with the first of its class, which is how the search read it.
//!
//! **The direct form.** Where the goal is a `<=`, a strict bound among them as its successor's, and its negation's multiplier is one, the facts' sum is the goal's view plus a constant `s >= 0` — `a <= b` and `b <= c` sum to `a <= c`, a strict fact to its successor's — so what the sum leaves of the goal's difference is `s`, and the theorem proves the goal's bound itself.
//!
//! **The refuting form.** Otherwise the proof splits on the goal's own decision, spelled as the bound's reduct spells it, so the case it hands its answer states what the bound reads, unless a case split it stands in decides that decision already, its guard the goal's comparison or its negation: there that split's own case is the goal's, and the proof is the answer the split would have taken. A goal that is `Bool/not` of a comparison, `a != b` among them, splits on the comparison, so where the goal fails the case is the comparison its negation states, which no law of `Bool`'s need read through a double negation. Where the goal holds the case is its proof. Where it fails the proof eliminates, with a zero-arm match, the proof of the facts with the negated goal of `+0 <= k`, `k` the negation of the constant their sum is, below zero, which computes to `False`. The negated goal is the bound `le_of_not` gives from the case where the goal is a `<=`, and where it is the negation of one the case itself: `a <= b` from `2 * a <= 2 * b` scales the negated goal `b + 1 <= a` by two and leaves `2 <= 0`.
//!
//! **The absurd form.** Where the goal is itself an empty proposition, the facts' proof of `+0 <= k` is the proof, `k` the negation of the constant their sum is, its type computing to that proposition; where the facts refute each other without the goal, it is eliminated by a zero-arm match in the goal's place.
//!
//! **A product with the negated goal** is proved from the negation's proof, which holds only where the split on the goal has it fail, so a certificate that uses the negation at all — directly or through a product — is written in the refuting form, whatever its multiplier.
//!
//! **A goal that is a disequality or an equality**, `n != 0` among them, is written in the refuting form alone, its negation being no one bound the facts' sum could meet. `a != b` negated is the equation, whose two bounds `Eql/Lawful`'s law gives from the case and the certificate weighs apart. `a == b` negated is the disequality, which the case proves and which is read as a disequality in scope is: a strict bound where reduction orders the two sides, and otherwise the two cases of a split on `a <= b`, each a combination of its own, so the split on the goal's decision stands inside each.
//!
//! **A certificate over case splits** is written as the split on each opened guard ([`split`]), `b <= a` for a truncated `a - b`, with each case's proof over the facts it adds. One over what every case states opens none: `a - b <= a` and `a <= b + (a - b)` are facts as they stand, and the combination that weighs them is written as one over the facts is.
//!
//! **A certificate is at `Int`.** A fact or a goal at `Nat` is read as its sides widened, each atom's value its variable widened: the bound at `Int` between the denotations computes to the bound between the widened sides, which `Int`'s definition steps to the bound at `Nat` between the variables, so a fact's proof is taken at its statement and the goal's bound is proved as stated. Over the atoms themselves the step would not be met: widening an atom an arm settles the sign of, `Int/to_nat(k)` under `+0 <= k`, computes to the operand it is, `k`, which is no widened natural.

use {
    super::{
        Certificate, Disjunction, Fact, Facts, Parts, Respelling, Split, Target, case_of,
        comparison_of, eliminate, global, in_scope, literal, qed, solved, split,
    },
    crate::{Context, Error, answers_guard},
    curios_algebra::{Integral, Operation},
    curios_common::{LinearSyntax, SyntaxName, recurse},
    curios_core::{Build, Free, Intrinsic, Nat, Probe, Subterm, Term},
    curios_num::{Integer, Natural},
    curios_surface::{Lowered, embed},
};

/// What writing a certificate came to.
pub enum Written {
    /// The proof, not yet checked.
    Proof(Lowered),
    /// A name the proof applies is not in scope: inside `/std`, an item compiled before the vocabulary.
    Unwritten,
}

/// The proof of the disjunction `tree`, from `last`, a proof of its last side written where every other side fails: a split on each other side in turn, left to right, which where the side holds proves the disjunction from it by `or/of_first` and `or/of_second` up the tree, and where it fails holds the next split, the last of them holding `last`. A side read as the operator a match says is proved as the operator is, and that proof restated of the match ([`Disjunction::as_stated`]). Each side's decision is a reduct, written through `respelling`.
pub fn disjoined(
    context: &mut Context,
    tree: &Disjunction,
    last: Lowered,
    respelling: &Respelling,
) -> Lowered {
    let proof = match &tree.parts {
        Parts::Side { .. } => last,
        Parts::Or(sides) => {
            let [left, right] = &**sides;
            let [first, second] = [left, right].map(|side| embed(&respelling.write(&side.stated)));
            let whole = match &tree.matched {
                Some(_) => Lowered::intrinsic(Intrinsic::BoolOr(first.clone(), second.clone())),
                None => embed(&respelling.write(&tree.stated)),
            };
            let statement = case_of(context, whole, true);
            let entailment = context.syntax().entailment;
            let (or_first, or_second) = (entailment.or_first, entailment.or_second);
            let last = recurse(|| disjoined(context, right, last, respelling));
            let fails = Lowered::apply(global(or_second), [first.clone(), second.clone(), last]);
            each_side(
                context,
                left,
                &|_: &mut Context, proof: Lowered| {
                    Lowered::apply(global(or_first), [first.clone(), second.clone(), proof])
                },
                &statement,
                fails,
                respelling,
            )
        }
    };
    tree.as_stated(context, proof)
}

/// A proof of `statement`: `holds` of a proof of `tree` where one of its sides holds, split on each side left to right, and `fails` where every side fails.
fn each_side(
    context: &mut Context,
    tree: &Disjunction,
    holds: &dyn Fn(&mut Context, Lowered) -> Lowered,
    statement: &Lowered,
    fails: Lowered,
    respelling: &Respelling,
) -> Lowered {
    // A proof of what `tree` is read as, where it holds.
    let read = |context: &mut Context, proof: Lowered| {
        let proof = tree.as_stated(context, proof);
        holds(context, proof)
    };
    match &tree.parts {
        Parts::Side { decision, case } => {
            let holds = read(context, Lowered::free_var(case));
            let guard = respelling.write(decision);
            split(context, &guard, *case, statement, fails, holds)
        }
        Parts::Or(sides) => {
            let [left, right] = &**sides;
            let [first, second] = [left, right].map(|side| embed(&respelling.write(&side.stated)));
            let entailment = context.syntax().entailment;
            let (or_first, or_second) = (entailment.or_first, entailment.or_second);
            let by_second = |context: &mut Context, proof: Lowered| {
                let sides = [first.clone(), second.clone(), proof];
                read(context, Lowered::apply(global(or_second), sides))
            };
            let fails =
                recurse(|| each_side(context, right, &by_second, statement, fails, respelling));
            let by_first = |context: &mut Context, proof: Lowered| {
                let sides = [first.clone(), second.clone(), proof];
                read(context, Lowered::apply(global(or_first), sides))
            };
            recurse(|| each_side(context, left, &by_first, statement, fails, respelling))
        }
    }
}

/// The proof of `statement` that `certificate` stands for over `facts`, the goal where there is one, and what its negation states, each reading it names written through `respelling`.
pub fn write(
    context: &mut Context,
    facts: &Facts,
    respelling: &Respelling,
    statement: &Lowered,
    goal: Option<&Target>,
    negated: &[Fact],
    certificate: &Certificate,
) -> Result<Written, Error> {
    let asked = match goal {
        Some(goal) => solved(context, &goal.decision).probed()?,
        None => None,
    }
    .filter(|asked| {
        matches!(&**asked, Subterm::Intrinsic(operation) if !matches!(operation, Intrinsic::Bool(_)))
    });
    let case = Case {
        statement,
        goal,
        negated,
        common: facts.common(),
        asked,
        respelling,
    };
    let mut arms = Vec::new();
    Ok(
        match case.write(
            context,
            facts.facts().to_vec(),
            facts.splits(),
            certificate,
            &mut arms,
        )? {
            Some(proof) => Written::Proof(proof),
            None => Written::Unwritten,
        },
    )
}

/// What every case of a certificate is written against.
struct Case<'a> {
    /// What each case proves, the bound itself.
    statement: &'a Lowered,
    goal: Option<&'a Target>,
    negated: &'a [Fact],
    /// What every case of the splits states, which a combination over no case may weigh.
    common: &'a [Fact],
    /// The goal's decision as reduction leaves it, by which an enclosing arm that decides it is told, as [`Split::asked`] tells a split.
    asked: Option<Term>,
    /// What a reading the proof names outside the function of its leaves is written through: a split's guard and the goal's decision, which the search read reduced.
    respelling: &'a Respelling<'a>,
}

impl Case<'_> {
    /// The proof of one case, over `facts`, the splits its path has not opened in `splits`: a split on the next one's guard, its arms each over its own facts, where the certificate opened it. `arms` is each split its path did open.
    fn write(
        &self,
        context: &mut Context,
        facts: Vec<Fact>,
        splits: &[Split],
        certificate: &Certificate,
        arms: &mut Vec<Arm>,
    ) -> Result<Option<Lowered>, Error> {
        match certificate {
            Certificate::Leaf(multipliers) => self.leaf(context, &facts, multipliers, arms),
            Certificate::Common(multipliers) => {
                let facts = facts.into_iter().chain(self.common.iter().cloned());
                self.leaf(context, &facts.collect::<Vec<_>>(), multipliers, arms)
            }
            Certificate::Split { holds, fails } => {
                // The search opens a split only where its path has one left, so a certificate that opens more is the search's own fault, and no name out of scope.
                let Some((opened, later)) = splits.split_first() else {
                    panic!(
                        "a certificate opens a split its path has none left of: {certificate:?}, over the forms {:?}",
                        facts.iter().map(|fact| &fact.form).collect::<Vec<_>>()
                    );
                };
                let with = |extra: &[Fact]| facts.iter().chain(extra).cloned().collect::<Vec<_>>();
                let depth = arms.len();
                arms.extend(Arm::of(opened, true));
                let Some(holds) = self.write(context, with(opened.holds()), later, holds, arms)?
                else {
                    return Ok(None);
                };
                arms.truncate(depth);
                arms.extend(Arm::of(opened, false));
                let Some(fails) = self.write(context, with(opened.fails()), later, fails, arms)?
                else {
                    return Ok(None);
                };
                arms.truncate(depth);
                Ok(Some(opened.proof(
                    context,
                    self.respelling,
                    self.statement,
                    fails,
                    holds,
                )))
            }
        }
    }

    /// What an arm the leaf stands in says of the goal's decision, and the variable that proves it there: where one's guard is the goal's comparison, the arm's case is the goal's, and a split on it there would have a case no value reaches. A guard whose reading fails answers nothing of the goal, and a budget that runs out reading one refuses the declaration for it.
    fn decided(&self, context: &mut Context, arms: &[Arm]) -> Result<Option<(bool, Free)>, Error> {
        let Some(asked) = self.asked.as_ref() else {
            return Ok(None);
        };
        for arm in arms {
            let answered = answers_guard(context, asked, &arm.asked)
                .probed()
                .map_err(|refusal| Error::reduce_exhausted(asked.clone(), refusal))?;
            if answered == Some(true) {
                return Ok(Some((arm.taken, arm.case)));
            }
        }
        Ok(None)
    }

    /// The proof one combination stands for: `multipliers` over `facts`, the negation's last, under the splits `arms` says its path opened.
    fn leaf(
        &self,
        context: &mut Context,
        facts: &[Fact],
        multipliers: &[Natural],
        arms: &[Arm],
    ) -> Result<Option<Lowered>, Error> {
        let (weights, goal_weights) = multipliers.split_at(facts.len());
        let used = weighted(facts, weights);
        let negations = weighted(self.negated, goal_weights);
        // A fact proved only where the goal fails: a product with its negation, or a case of the split an equality's negation is.
        let through_goal = used.iter().any(|(fact, _)| fact.origin.negates());

        let Some(goal) = self.goal else {
            // The goal is empty, and the facts' sum refutes: a proof of a proposition that computes to it.
            return Ok(proved(context, &used, None, self.respelling));
        };
        // The facts refute each other without the goal.
        if negations.is_empty() && !through_goal {
            return Ok(proved(context, &used, None, self.respelling)
                .map(|refuted| eliminate(context, refuted)));
        }
        let direct = goal.relation == Operation::AtMost
            && matches!(negations.as_slice(), [(_, weight)] if **weight == Natural::from(1u32))
            && !through_goal;
        if direct {
            return Ok(proved(context, &used, Some(goal), self.respelling));
        }
        let with_goal = used.into_iter().chain(negations).collect::<Vec<_>>();
        Ok(match self.decided(context, arms)? {
            // An enclosing arm decides the goal: its case proves it, or the negation the facts cite the goal's variable for.
            Some((true, case)) => summable(context).then(|| Lowered::free_var(&case)),
            Some((false, case)) => {
                let Some(refuted) = proved(context, &with_goal, None, self.respelling) else {
                    return Ok(None);
                };
                let fails = eliminate(context, refuted);
                let guard = embed(&self.respelling.write(&goal.guard));
                let stated = case_of(context, guard, goal.negates);
                Some(Lowered::let_(
                    &goal.case,
                    stated,
                    Lowered::free_var(&case),
                    fails,
                ))
            }
            None => {
                let Some(refuted) = proved(context, &with_goal, None, self.respelling) else {
                    return Ok(None);
                };
                let refuted = eliminate(context, refuted);
                let shown = Lowered::free_var(&goal.case);
                let guard = self.respelling.write(&goal.guard);
                let (fails, holds) = match goal.negates {
                    true => (shown, refuted),
                    false => (refuted, shown),
                };
                Some(split(
                    context,
                    &guard,
                    goal.case,
                    self.statement,
                    fails,
                    holds,
                ))
            }
        })
    }
}

/// A split the path to a leaf opened: its guard as reduction leaves it, the case taken, and the variable that proves it there.
struct Arm {
    asked: Term,
    taken: bool,
    case: Free,
}

impl Arm {
    /// `None` where the split's guard is no operation left standing, which decides no goal.
    fn of(split: &Split, taken: bool) -> Option<Arm> {
        split.asked().map(|asked| Arm {
            asked: asked.clone(),
            taken,
            case: split.case(),
        })
    }
}

/// Each of `facts` a combination weighs, beside its weight.
fn weighted<'a>(facts: &'a [Fact], weights: &'a [Natural]) -> Vec<(&'a Fact, &'a Natural)> {
    facts
        .iter()
        .zip(weights)
        .filter(|(_, weight)| !weight.is_zero())
        .collect()
}

/// Whether every name a certificate applies is in scope: inside `/std`, an item compiled before the vocabulary has none of them.
fn summable(context: &Context) -> bool {
    let LinearSyntax {
        whole,
        atom,
        literal,
        add,
        sub,
        mul,
        leaf,
        branch,
    } = context.syntax().entailment.linear;
    in_scope(
        context,
        &[whole, atom, literal, add, sub, mul, leaf, branch],
    )
}

/// The proof `used`, each weighed, closes to through `/std/Int/linear`'s theorem: of `target`'s bound where it meets one, and otherwise of `+0 <= k` for the constant `k` the facts' combination leaves, which computes to `False` where they refute. `None` where a name it applies is not in scope.
///
/// It is `whole(env, facts, left, right, True/qed())` applied to each fact's proof in turn, written over variables ([`Places`]): each fact's sides and the target's read as polynomials over the places of their atoms, each atom put for a variable at its carrier, the environment's leaves those variables, and the check the theorem's own computation, that the facts' sum, each weighed, leaves the target's difference a constant no less than nought. Each fact's proof is a variable too, at the bound between that fact's readings at its own carrier, where its proof proves it, and the theorem's result is stated at the bound between the target's readings: so conversion holds the bound at `Int` between the denotations one with the bound at a fact's or the target's carrier over the variables alone, where a widened variable is no term that computes, and holds the leaves and proofs put back one with the facts and the target as stated. Widened over the leaves, an atom an arm settles the sign of, `Int/to_nat(k)` under `+0 <= k`, would compute to the operand it is, `k`, and no bound at `Nat` would be met again. The function of the variables is applied once to the atoms and the facts' proofs, each written through `respelling`, and nothing else names a term of the program.
fn proved(
    context: &mut Context,
    used: &[(&Fact, &Natural)],
    target: Option<&Target>,
    respelling: &Respelling,
) -> Option<Lowered> {
    if !summable(context) {
        return None;
    }
    let linear = context.syntax().entailment.linear;
    let holds = context.syntax().proof.holds;
    let mut places = Places::default();
    let mut facts = Vec::with_capacity(used.len());
    let mut hypotheses = Vec::with_capacity(used.len());
    for (fact, weight) in used {
        let [left, right] = fact
            .read
            .each_ref()
            .map(|side| places.side(context, linear, fact.carrier, side));
        let stated = Lowered::apply(
            global(holds),
            [embed(&Term::intrinsic(comparison_of(
                fact.carrier,
                Operation::AtMost,
                &left.over,
                &right.over,
            )))],
        );
        hypotheses.push((context.fresh(None), stated, &fact.proof));
        let weight = embed(&literal(Integral::Natural, (*weight).clone()));
        facts.push(Lowered::tuple([weight, left.polynomial, right.polynomial]));
    }
    let (left, right, stated) = match target {
        Some(goal) => {
            let [left, right] = goal
                .read
                .each_ref()
                .map(|side| places.side(context, linear, goal.carrier, side));
            let stated = Lowered::apply(
                global(holds),
                [embed(&Term::intrinsic(comparison_of(
                    goal.carrier,
                    Operation::AtMost,
                    &left.over,
                    &right.over,
                )))],
            );
            (left.polynomial, right.polynomial, Some(stated))
        }
        // The facts' sum, each weighed, is `Σ wᵢ·(leftᵢ - rightᵢ)`, whose atoms cancel to leave a constant above nought: `+0 <= k` for `k` its negation is false, and leaves nought of what the sum is. Its type is closed, so nothing over the variables states it.
        None => {
            let excess = used.iter().fold(Integer::from(0), |total, (fact, weight)| {
                total + fact.form.constant.clone() * Integer::from((*weight).clone())
            });
            let [left, right] = [Integer::from(0), -excess].map(|value| constant(linear, value));
            (left, right, None)
        }
    };
    let facts = Lowered::intrinsic(Intrinsic::List {
        element: Lowered::hole(context.mint_metavar()),
        items: facts.into(),
    });
    let whole = Lowered::apply(
        global(linear.whole),
        [places.environment(linear), facts, left, right, qed(context)],
    );
    let body = hypotheses.iter().fold(whole, |applied, (variable, _, _)| {
        Lowered::apply(applied, [Lowered::free_var(variable)])
    });
    let body = match stated {
        Some(stated) => {
            let proved = context.fresh(None);
            Lowered::let_(&proved, stated, body, Lowered::free_var(&proved))
        }
        None => body,
    };
    let (binders, arguments): (Vec<_>, Vec<_>) = places
        .atoms
        .into_iter()
        .map(|atom| {
            let type_ = embed(&atom.type_);
            ((atom.variable, type_), embed(&respelling.write(&atom.term)))
        })
        .chain(hypotheses.into_iter().map(|(variable, stated, proof)| {
            let proof = proof.map_core(|operand| embed(&respelling.write(operand)));
            ((variable, stated), proof)
        }))
        .unzip();
    Some(match binders.is_empty() {
        true => body,
        false => Lowered::apply(Lowered::func(binders, body), arguments),
    })
}

/// An atom of a certificate: the term the search read, the variable put for it, the variable's type, the carrier the atom was read at, and its leaf in the environment, the variable at `Int`.
struct Atom {
    term: Term,
    variable: Free,
    type_: Term,
    leaf: Term,
}

impl Atom {
    /// `term` read at `Int`: a variable of `Int`, its own leaf.
    fn integer(term: Term, variable: Free) -> Self {
        let leaf = Term::free_var(&variable);
        Self {
            term,
            variable,
            type_: Term::intrinsic(Intrinsic::IntType),
            leaf,
        }
    }

    /// `term` read at `Nat`: a variable of `Nat`, widened at its leaf.
    fn natural(term: Term, variable: Free) -> Self {
        let leaf = Term::intrinsic(Intrinsic::NatToInt(Term::free_var(&variable)));
        Self {
            term,
            variable,
            type_: Term::intrinsic(Intrinsic::NatType),
            leaf,
        }
    }
}

/// A side of a bound, read at its carrier: the polynomial of `/std/Int/linear` it is, and the side itself with each atom put for its variable.
struct Side {
    polynomial: Lowered,
    over: Term,
}

/// The atoms a certificate's polynomials read, each at its place, in the order met: what the environment's leaves are.
#[derive(Default)]
struct Places {
    atoms: Vec<Atom>,
}

impl Places {
    /// `term`, read at `carrier`: a literal, a sum, a difference and a product taken apart, a natural's widened, and any other term an atom put at its place. Two atoms are one where they are one term as written: the sides are handed in as the search read them, each atom the first of its class.
    fn side(
        &mut self,
        context: &mut Context,
        linear: LinearSyntax,
        carrier: Integral,
        term: &Term,
    ) -> Side {
        match carrier {
            Integral::Natural => self.natural(context, linear, term),
            Integral::Integer => self.integer(context, linear, term),
        }
    }

    fn integer(&mut self, context: &mut Context, linear: LinearSyntax, term: &Term) -> Side {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return self.atom(context, linear, term, Atom::integer);
        };
        let mut pair = |name: SyntaxName,
                        former: fn(Term, Term) -> Intrinsic<Term>,
                        left: &Term,
                        right: &Term| {
            let left = recurse(|| self.integer(context, linear, left));
            let right = recurse(|| self.integer(context, linear, right));
            Side {
                polynomial: Lowered::apply(global(name), [left.polynomial, right.polynomial]),
                over: Term::intrinsic(former(left.over, right.over)),
            }
        };
        match intrinsic {
            Intrinsic::Int(value) => Side {
                polynomial: constant(linear, value.clone()),
                over: term.clone(),
            },
            Intrinsic::IntAdd(left, right) => pair(linear.add, Intrinsic::IntAdd, left, right),
            Intrinsic::IntSub(left, right) => pair(linear.sub, Intrinsic::IntSub, left, right),
            Intrinsic::IntMul(left, right) => pair(linear.mul, Intrinsic::IntMul, left, right),
            Intrinsic::NatToInt(natural) => {
                let natural = recurse(|| self.natural(context, linear, natural));
                Side {
                    polynomial: natural.polynomial,
                    over: Term::intrinsic(Intrinsic::NatToInt(natural.over)),
                }
            }
            _ => self.atom(context, linear, term, Atom::integer),
        }
    }

    /// A natural, widened: its successors over an operand are the sum with their count, which `Int`'s definition steps the widened successors to, as it steps a sum or a product of widened naturals to the widened sum or product.
    fn natural(&mut self, context: &mut Context, linear: LinearSyntax, term: &Term) -> Side {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return self.atom(context, linear, term, Atom::natural);
        };
        let mut pair = |name: SyntaxName,
                        former: fn(Term, Term) -> Intrinsic<Term>,
                        left: &Term,
                        right: &Term| {
            let left = recurse(|| self.natural(context, linear, left));
            let right = recurse(|| self.natural(context, linear, right));
            Side {
                polynomial: Lowered::apply(global(name), [left.polynomial, right.polynomial]),
                over: Term::intrinsic(former(left.over, right.over)),
            }
        };
        match intrinsic {
            Intrinsic::Nat(Nat::Zero) => Side {
                polynomial: constant(linear, Integer::from(0)),
                over: term.clone(),
            },
            Intrinsic::Nat(Nat::Succ(floor, inner)) => {
                let count = constant(linear, Integer::from(floor.clone()));
                match &**inner {
                    Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)) => Side {
                        polynomial: count,
                        over: term.clone(),
                    },
                    _ => {
                        let inner = recurse(|| self.natural(context, linear, inner));
                        Side {
                            polynomial: Lowered::apply(
                                global(linear.add),
                                [inner.polynomial, count],
                            ),
                            over: Term::intrinsic(Intrinsic::Nat(Nat::Succ(
                                floor.clone(),
                                inner.over,
                            ))),
                        }
                    }
                }
            }
            Intrinsic::NatAdd(left, right) => pair(linear.add, Intrinsic::NatAdd, left, right),
            Intrinsic::NatMul(left, right) => pair(linear.mul, Intrinsic::NatMul, left, right),
            _ => self.atom(context, linear, term, Atom::natural),
        }
    }

    /// `Poly/atom` at `term`'s place, an atom read as `read` reads one, and the variable put for it.
    fn atom(
        &mut self,
        context: &mut Context,
        linear: LinearSyntax,
        term: &Term,
        read: fn(Term, Free) -> Atom,
    ) -> Side {
        let place = match self.atoms.iter().position(|atom| &atom.term == term) {
            Some(place) => place,
            None => {
                self.atoms.push(read(term.clone(), context.fresh(None)));
                self.atoms.len() - 1
            }
        };
        Side {
            polynomial: Lowered::apply(
                global(linear.atom),
                [embed(&literal(Integral::Natural, place))],
            ),
            over: Term::free_var(&self.atoms[place].variable),
        }
    }

    /// The environment the polynomials are denoted over: a tree of `Env/branch`es balanced over the places, each leaf the variable put for an atom at `Int`, a natural's widened. Where no atom was met, the one leaf is nought, which no place reads.
    fn environment(&self, linear: LinearSyntax) -> Lowered {
        let leaves = self
            .atoms
            .iter()
            .map(|atom| Lowered::apply(global(linear.leaf), [embed(&atom.leaf)]))
            .collect::<Vec<_>>();
        match leaves.is_empty() {
            true => Lowered::apply(
                global(linear.leaf),
                [embed(&Term::intrinsic(Intrinsic::Int(Integer::from(0))))],
            ),
            false => balanced(linear, leaves, 0),
        }
    }
}

/// `leaves`, the first at place `from`, as one tree of `Env/branch`es, each pivot the place its second half starts at.
fn balanced(linear: LinearSyntax, mut leaves: Vec<Lowered>, from: usize) -> Lowered {
    if leaves.len() == 1 {
        return leaves.remove(0);
    }
    let high = leaves.split_off(leaves.len() / 2);
    let pivot = from + leaves.len();
    Lowered::apply(
        global(linear.branch),
        [
            embed(&literal(Integral::Natural, pivot)),
            balanced(linear, leaves, from),
            balanced(linear, high, pivot),
        ],
    )
}

/// `Poly/literal(value)`.
fn constant(linear: LinearSyntax, value: Integer) -> Lowered {
    Lowered::apply(
        global(linear.literal),
        [embed(&Term::intrinsic(Intrinsic::Int(value)))],
    )
}
