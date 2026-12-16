//! The proof a certificate stands for, written as the term an author would write, so that elaboration and both checkers judge it as they judge written code.
//!
//! **A certificate is a sum of facts.** Each fact enters as a `Le` at its carrier — a strict fact as its successor, a bound that fails as the one `le_of_not` gives, an equation as its two bounds — scaled by its multiplier through `le_scale`, and `le_add` adds two, each a law of `/std/ops/OrderedSemiring` cited at the carrier ([`cited`]). The sum is closed by an equation the elaborator proves a step at a time ([`Moves`]): its bound `le(L, R)` is `le(+0, R - L)` by `/std/ops/OrderedRing`'s `le_sub_nonneg`, and `R - L` is taken to what the form needs, each move a law of `/std/ops/Semiring` cited at `Int`.
//!
//! **The proof is written over variables.** The sum and the moves are written between the sides as the search read them, which each fact and the goal keep beside their sides as written ([`Fact::read`]), each atom the first of its class, so two spellings of one atom are one leaf; and each leaf of those sides is put for a variable, each fact's proof for a variable at its bound between them, and the proof is the function of the variables applied once to the leaves and the proofs ([`Leaves`]). A sum restates its operands at each step and a move names the terms it relates, so a side written out where they stand would be written a time for each, with whatever it holds: a reduct of any size, or a call holding a proof of its own, such as `log2(n / 2)`'s of `0 < n / 2`, itself a written proof. The proof's type is the bound between the goal's readings, the leaves put back, which conversion holds one with the bound as stated, as it holds each fact's proof at the bound between that fact's readings; what is left to conversion is computation, the literals folded and each side reduced, and each atom one with the first of its class, which is how the search read it.
//!
//! **The direct form.** Where the goal is a `<=`, a strict bound among them as its successor's, and its negation's multiplier is one, the facts' sum is the goal's view plus a constant `s >= 0` — `a <= b` and `b <= c` sum to `a <= c`, a strict fact to its successor's — and the sum with the literal fact `0 <= s` is a bound whose difference is the goal's: the equation between the two differences carries it to the goal's bound.
//!
//! **The refuting form.** Otherwise the proof splits on the goal's own decision, spelled as the bound's reduct spells it, so the case it hands its answer states what the bound reads, unless a case split it stands in decides that decision already, its guard the goal's comparison or its negation: there that split's own case is the goal's, and the proof is the answer the split would have taken. A goal that is `Bool/not` of a comparison, `a != b` among them, splits on the comparison, so where the goal fails the case is the comparison its negation states, which no law of `Bool`'s need read through a double negation. Where the goal holds the case is its proof. Where it fails the proof eliminates, with a zero-arm match, the sum of the facts with the negated goal, its difference spelled as the constant it is: `le(+0, k)` for a `k` below zero, which computes to `False`. The negated goal is the bound `le_of_not` gives from the case where the goal is a `<=`, and where it is the negation of one the case itself: `a <= b` from `2 * a <= 2 * b` scales the negated goal `b + 1 <= a` by two and leaves `2 <= 0`.
//!
//! **The absurd form.** Where the goal is itself an empty proposition, the sum of the facts carried to its constant is the proof, its type computing to that proposition; where the facts refute each other without the goal, it is eliminated by a zero-arm match in the goal's place.
//!
//! **A product with the negated goal** is proved from the negation's proof, which holds only where the split on the goal has it fail, so a certificate that uses the negation at all — directly or through a product — is written in the refuting form, whatever its multiplier.
//!
//! **A goal that is a disequality or an equality**, `n != 0` among them, is written in the refuting form alone, its negation being no one bound the facts' sum could meet. `a != b` negated is the equation, whose two bounds `Eql/Lawful`'s law gives from the case and the certificate weighs apart. `a == b` negated is the disequality, which the case proves and which is read as a disequality in scope is: a strict bound where reduction orders the two sides, and otherwise the two cases of a split on `a <= b`, each a combination of its own, so the split on the goal's decision stands inside each.
//!
//! **A certificate over case splits** is written as the split on each opened guard ([`split`]), `b <= a` for a truncated `a - b`, with each case's proof over the facts it adds. One over what every case states opens none: `a - b <= a` and `a <= b + (a - b)` are facts as they stand, and the combination that weighs them is written as one over the facts is.
//!
//! **The carrier of a sum** is `Int` where the goal or any fact it sums is at `Int`, and `Nat` otherwise. A `Nat` fact enters an `Int` sum as its sides widened, the proposition `le` at `Int` steps to by its definition. `Nat` addition never truncates, so a `Nat` sum is exact, and its equation is proved at `Int` over its sides widened, the bound carried there and back by that step, which `Eq/refl()` proves at its statement.

use {
    super::{
        Certificate, Disjunction, Equation, Fact, Facts, Leaves, Moves, Respelling, Split, Target,
        add, case_of, cited, cited_at, citing, eliminate, global, in_scope, literal, multiply, qed,
        solved, split,
    },
    crate::{Context, Error, answers_guard},
    curios_algebra::{Carrier, Operation},
    curios_common::{Plicity, recurse},
    curios_core::{Build, Free, Global, Intrinsic, Probe, Subterm, Term},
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

/// The proof of the disjunction `tree`, from `last`, a proof of its last side written where every other side fails: a split on each other side in turn, left to right, which where the side holds proves the disjunction from it by `or/of_first` and `or/of_second` up the tree, and where it fails holds the next split, the last of them holding `last`. Each side's decision is a reduct, written through `respelling`.
pub fn disjoined(
    context: &mut Context,
    tree: &Disjunction,
    last: Lowered,
    respelling: &Respelling,
) -> Lowered {
    match tree {
        Disjunction::Side { .. } => last,
        Disjunction::Or { whole, left, right } => {
            let statement = case_of(context, embed(&respelling.write(whole)), true);
            let (first, second) = (
                respelling.write(left.decision()),
                respelling.write(right.decision()),
            );
            let fails = Lowered::apply(
                global(context.syntax().entailment.or_second),
                [
                    embed(&first),
                    embed(&second),
                    recurse(|| disjoined(context, right, last, respelling)),
                ],
            );
            let or_first = context.syntax().entailment.or_first;
            each_side(
                context,
                left,
                &|proof: Lowered| {
                    Lowered::apply(global(or_first), [embed(&first), embed(&second), proof])
                },
                &statement,
                fails,
                respelling,
            )
        }
    }
}

/// A proof of `statement`: `holds` of a proof of `tree` where one of its sides holds, split on each side left to right, and `fails` where every side fails.
fn each_side(
    context: &mut Context,
    tree: &Disjunction,
    holds: &dyn Fn(Lowered) -> Lowered,
    statement: &Lowered,
    fails: Lowered,
    respelling: &Respelling,
) -> Lowered {
    match tree {
        Disjunction::Side { decision, case } => {
            let holds = holds(Lowered::free_var(case));
            let guard = respelling.write(decision);
            split(context, &guard, *case, statement, fails, holds)
        }
        Disjunction::Or { left, right, .. } => {
            let entailment = context.syntax().entailment;
            let (first, second) = (
                respelling.write(left.decision()),
                respelling.write(right.decision()),
            );
            let (or_first, or_second) = (entailment.or_first, entailment.or_second);
            let by_second = |proof: Lowered| {
                holds(Lowered::apply(
                    global(or_second),
                    [embed(&first), embed(&second), proof],
                ))
            };
            let fails =
                recurse(|| each_side(context, right, &by_second, statement, fails, respelling));
            let by_first = |proof: Lowered| {
                holds(Lowered::apply(
                    global(or_first),
                    [embed(&first), embed(&second), proof],
                ))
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
                let Some((opened, later)) = splits.split_first() else {
                    return Ok(None);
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
        let integer = self
            .goal
            .is_some_and(|goal| goal.carrier == Carrier::Integer)
            || used
                .iter()
                .any(|(fact, _)| fact.carrier == Carrier::Integer);
        let carrier = match integer {
            true => Carrier::Integer,
            false => Carrier::Natural,
        };
        let none = Integer::from(0);
        // A fact proved only where the goal fails: a product with its negation, or a case of the split an equality's negation is.
        let through_goal = used.iter().any(|(fact, _)| fact.origin.negates());

        let Some(goal) = self.goal else {
            // The goal is empty, and the facts' sum refutes: a proof of a proposition that computes to it.
            return Ok(proved(context, carrier, &used, none, None, self.respelling));
        };
        // The facts refute each other without the goal.
        if negations.is_empty() && !through_goal {
            return Ok(proved(context, carrier, &used, none, None, self.respelling)
                .map(|refuted| eliminate(context, refuted)));
        }
        let direct = goal.relation == Operation::AtMost
            && matches!(negations.as_slice(), [(_, weight)] if **weight == Natural::from(1u32))
            && !through_goal;
        if direct {
            let slack = slack(&used, goal);
            return Ok(proved(
                context,
                carrier,
                &used,
                slack,
                Some(goal),
                self.respelling,
            ));
        }
        let with_goal = used.into_iter().chain(negations).collect::<Vec<_>>();
        Ok(match self.decided(context, arms)? {
            // An enclosing arm decides the goal: its case proves it, or the negation the facts cite the goal's variable for.
            Some((true, case)) => summable(context).then(|| Lowered::free_var(&case)),
            Some((false, case)) => {
                let Some(refuted) =
                    proved(context, carrier, &with_goal, none, None, self.respelling)
                else {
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
                let Some(refuted) =
                    proved(context, carrier, &with_goal, none, None, self.respelling)
                else {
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

/// The constant `s` by which the facts' weighted sum exceeds the goal's view, `Σ wᵢ·fᵢ = g + s`: read off the constants alone, since the monomials cancel exactly where the negated goal's multiplier is one. It is the certificate's constant less one, so it is never negative.
fn slack(used: &[(&Fact, &Natural)], goal: &Target) -> Integer {
    let total = used.iter().fold(Integer::from(0), |total, (fact, weight)| {
        total + fact.form.constant.clone() * Integer::from((*weight).clone())
    });
    total - goal.form.constant.clone()
}

/// A bound `left <= right` at `carrier`, between terms over the proof's variables ([`Leaves`]).
struct Bound {
    carrier: Carrier,
    left: Term,
    right: Term,
}

/// A bound the facts' weighted sum proves, by `proof`.
struct Chain {
    bound: Bound,
    proof: Lowered,
}

/// Whether every name a sum and its closing apply is in scope, a law's being its concept: inside `/std`, an item compiled before the vocabulary has none of them.
fn summable(context: &Context) -> bool {
    let syntax = context.syntax();
    let mut names = vec![
        syntax.entailment.ordered_semiring.concept(),
        syntax.entailment.ordered_ring.concept(),
        syntax.equality.refl,
        syntax.equality.subst,
    ];
    names.extend(Moves::names(context));
    in_scope(context, &names)
}

/// The proof the weighted sum of `used` at `carrier`, less `slack`, closes to ([`closed`]): of `target`'s bound where it meets one, and otherwise of `le(+0, k)` for the constant `k` its difference is. `None` where a name it applies is not in scope.
///
/// It is written over variables ([`Leaves`]): each leaf of the facts' readings and the target's, and each fact's proof at its bound between its readings, so the sum, which restates its operands at each step, and the moves, which name the terms they relate, write each leaf once. Its type is the bound between the target's readings, the leaves put back, which conversion holds one with the bound as stated, as it holds each fact's. The leaves and the proofs are put back through `respelling`, each reduct as the operand stated beside it, and nothing over the variables is.
fn proved(
    context: &mut Context,
    carrier: Carrier,
    used: &[(&Fact, &Natural)],
    slack: Integer,
    target: Option<&Target>,
    respelling: &Respelling,
) -> Option<Lowered> {
    if !summable(context) {
        return None;
    }
    let entailment = context.syntax().entailment;
    let order = citing(context, entailment.ordered_semiring.concept(), carrier)?;
    let ring_order = citing(context, entailment.ordered_ring.concept(), Carrier::Integer)?;
    let moves = Moves::new(context)?;
    let holds = context.syntax().proof.holds;
    let mut leaves = Leaves::default();
    let mut chains = Vec::with_capacity(used.len() + 1);
    for (fact, weight) in used {
        // Stated at the fact's own carrier, where its proof proves it, and widened only over the variables, where the step is `<=`'s own: widened over the leaves, a magnitude an arm settles the sign of is the operand it is and no natural the step meets.
        let [left, right] = fact
            .read
            .each_ref()
            .map(|side| leaves.at(context, fact.carrier, side));
        let type_ = Lowered::apply(
            global(holds),
            [embed(&le(fact.carrier, left.clone(), right.clone()))],
        );
        let proof = leaves.hypothesis(context, type_, fact.proof.clone());
        let [left, right] = [left, right].map(|side| match (fact.carrier, carrier) {
            (Carrier::Natural, Carrier::Integer) => widened(fact.carrier, side),
            _ => side,
        });
        let bound = Bound {
            carrier,
            left,
            right,
        };
        chains.push(scaled(context, order, Chain { bound, proof }, weight));
    }
    // The literal fact `0 <= slack`, which computes: what is left over, and what a bound no fact is weighed for is closed from, `n <= n` among them.
    if slack > Integer::from(0) || chains.is_empty() {
        chains.push(Chain {
            bound: Bound {
                carrier,
                left: literal(carrier, 0u32),
                right: literal(carrier, slack.magnitude()),
            },
            proof: qed(context),
        });
    }
    let chain = sum(context, order, chains)?;
    let target = target.map(|goal| bound_of(context, &mut leaves, goal));
    let proof = closed(context, moves, ring_order, chain, target);
    Some(leaves.over(proof, respelling))
}

/// The sum of `chains`, each a bound at one carrier: a proof of `Le(L, R)` whose `L - R` is the sum of theirs. `None` where there are none.
fn sum(context: &mut Context, witness: Global, chains: Vec<Chain>) -> Option<Chain> {
    let le_add = context.syntax().entailment.ordered_semiring.le_add;
    chains.into_iter().reduce(|chain, next| {
        let carrier = chain.bound.carrier;
        let arguments = [
            (Plicity::Implicit, embed(&chain.bound.left)),
            (Plicity::Implicit, embed(&chain.bound.right)),
            (Plicity::Implicit, embed(&next.bound.left)),
            (Plicity::Implicit, embed(&next.bound.right)),
            (Plicity::Explicit, chain.proof),
            (Plicity::Explicit, next.proof),
        ];
        let proof = cited(witness, le_add, arguments);
        Chain {
            bound: Bound {
                carrier,
                left: add(carrier, chain.bound.left, next.bound.left),
                right: add(carrier, chain.bound.right, next.bound.right),
            },
            proof,
        }
    })
}

/// The goal, a `<=`, at its carrier, between its readings with each leaf put for its variable.
fn bound_of(context: &mut Context, leaves: &mut Leaves, goal: &Target) -> Bound {
    let carrier = goal.carrier;
    let [left, right] = goal
        .read
        .each_ref()
        .map(|side| leaves.at(context, carrier, side));
    Bound {
        carrier,
        left,
        right,
    }
}

/// The proof `chain` closes to: of the bound `target` where it meets one, and otherwise of `le(+0, k)` for the constant `k` its difference is, which computes to `False` where the chain refutes.
///
/// The chain's bound is carried across an equation of its difference by `le_sub_nonneg` at `Int`, `le(x, y) = le(+0, y - x)`: to the target's difference, which the step writer equates with it ([`Moves::equate`]), and back to the target's bound by the same law; or to the constant, which it spells ([`Moves::spelled`]). Each is at `Int`, a bound at `Nat` carried to the bound between its sides widened and back by `le`'s own step at `Int`, `le(of_nat(a), of_nat(b)) = (a <= b)`, which `Eq/refl()` proves at its statement.
fn closed(
    context: &mut Context,
    mut moves: Moves,
    witness: Global,
    chain: Chain,
    target: Option<Bound>,
) -> Lowered {
    let syntax = context.syntax();
    let (equality, holds) = (syntax.equality, syntax.proof.holds);
    let le_sub_nonneg = syntax.entailment.ordered_ring.le_sub_nonneg;
    let carried = |left: Term, right: Term| Equation {
        type_: bool_type(),
        left: int_le(left.clone(), right.clone()),
        right: int_le(int_zero(), difference(left.clone(), right.clone())),
        proof: Some(cited_at(
            witness,
            le_sub_nonneg,
            [embed(&left), embed(&right)],
        )),
    };
    // A bound at `Nat` is the bound between its sides widened by a step of its own, which names its two sides, not by a conversion the steps around it leave unsaid: the sides are over the proof's variables, where each is a widened natural the step meets.
    let narrowed = |bound: &Bound| {
        (bound.carrier == Carrier::Natural).then(|| Equation {
            type_: bool_type(),
            left: int_le(
                widened(bound.carrier, bound.left.clone()),
                widened(bound.carrier, bound.right.clone()),
            ),
            right: Term::intrinsic(Intrinsic::NatLe(bound.left.clone(), bound.right.clone())),
            proof: Some(Lowered::apply(global(equality.refl), Vec::<Lowered>::new())),
        })
    };
    let Chain {
        bound,
        proof: summed,
    } = chain;
    let start = narrowed(&bound).map(|equation| moves.sym(equation));
    let Bound {
        carrier,
        left,
        right,
    } = bound;
    let (left, right) = (widened(carrier, left), widened(carrier, right));
    let chained = difference(left.clone(), right.clone());
    let (equation, back) = match target {
        Some(target) => {
            let end = narrowed(&target);
            let Bound {
                carrier,
                left: target_left,
                right: target_right,
            } = target;
            let (target_left, target_right) = (
                widened(carrier, target_left),
                widened(carrier, target_right),
            );
            let target = difference(target_left.clone(), target_right.clone());
            let equation = moves.equate(context, &chained, &target);
            let back = moves.sym(carried(target_left, target_right));
            let back = match end {
                Some(end) => moves.trans(back, end),
                None => back,
            };
            (equation, Some(back))
        }
        None => (moves.spelled(context, &chained), None),
    };
    let equation = moves.under_at(
        context,
        &bool_type(),
        |hole| int_le(int_zero(), hole),
        equation,
    );
    let carried = carried(left, right);
    let mut equation = moves.trans(carried, equation);
    if let Some(start) = start {
        equation = moves.trans(start, equation);
    }
    if let Some(back) = back {
        equation = moves.trans(equation, back);
    }
    let binder = context.fresh(None);
    let motive = Lowered::func(
        [(binder, embed(&bool_type()))],
        Lowered::apply(global(holds), [Lowered::free_var(&binder)]),
    );
    let proof = equation
        .proof
        .unwrap_or_else(|| Lowered::apply(global(equality.refl), Vec::<Lowered>::new()));
    Lowered::apply_marked(
        global(equality.subst),
        [
            (Plicity::Implicit, embed(&bool_type())),
            (Plicity::Implicit, embed(&equation.left)),
            (Plicity::Implicit, embed(&equation.right)),
            (Plicity::Explicit, motive),
            (Plicity::Explicit, proof),
            (Plicity::Explicit, summed),
        ],
    )
}

/// `side` as an integer: widened where it is at `Nat`.
fn widened(carrier: Carrier, side: Term) -> Term {
    match carrier {
        Carrier::Natural => Term::intrinsic(Intrinsic::NatToInt(side)),
        _ => side,
    }
}

/// `right - left` at `Int`, the difference `le(left, right)` is carried across.
fn difference(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntSub(right, left))
}

fn int_le(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntLe(left, right))
}

fn int_zero() -> Term {
    literal(Carrier::Integer, 0u32)
}

fn bool_type() -> Term {
    Term::intrinsic(Intrinsic::BoolType)
}

/// `chain` scaled by `weight`.
fn scaled(context: &mut Context, witness: Global, chain: Chain, weight: &Natural) -> Chain {
    if *weight == Natural::from(1u32) {
        return chain;
    }
    let Chain {
        bound: Bound {
            carrier,
            left,
            right,
        },
        proof,
    } = chain;
    let k = literal(carrier, weight.clone());
    // The law asks that the factor is no less than nought, which a literal computes.
    let arguments = [
        (Plicity::Implicit, embed(&left)),
        (Plicity::Implicit, embed(&right)),
        (Plicity::Explicit, embed(&k)),
        (Plicity::Explicit, proof),
        (Plicity::Explicit, qed(context)),
    ];
    let le_scale = context.syntax().entailment.ordered_semiring.le_scale;
    let proof = cited(witness, le_scale, arguments);
    Chain {
        bound: Bound {
            carrier,
            left: multiply(carrier, left, k.clone()),
            right: multiply(carrier, right, k),
        },
        proof,
    }
}

/// `left <= right` at `carrier`.
fn le(carrier: Carrier, left: Term, right: Term) -> Term {
    match carrier {
        Carrier::Natural => Term::intrinsic(Intrinsic::NatLe(left, right)),
        _ => int_le(left, right),
    }
}
