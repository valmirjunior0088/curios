//! The proof a certificate stands for, written as the term an author would write, so that elaboration and both checkers judge it as they judge written code.
//!
//! **A certificate is a sum of facts.** Each fact enters as a `Le` at its carrier — a strict fact as its successor, a guard's false arm through its dual, an equation as its two bounds — scaled by its multiplier through `le/mul_mono_r`, and `le/add` adds two. Conversion's cancellation does the rest: a sum whose sides differ by a constant reduces to `True` or `False`, which is clause 1 of what `curios-core`'s `linear` module says conversion decides.
//!
//! **The direct form.** Where the goal is a `<` or a `<=` and its negation's multiplier is one, the facts' sum is the goal's view plus a constant `s >= 0` — `a <= b` and `b <= c` sum to `a <= c`, a strict fact to its successor's — and the sum with the literal fact `0 <= s` is the proof, one proposition with the goal by clause 5.
//!
//! **The refuting form.** Otherwise the proof splits on the goal's own decision, spelled as the bound's reduct spells it, so the arm's refinement is keyed where the bound reads it, unless a case split it stands in decides that decision already, its guard the goal's comparison or its negation: there the arm's refinement answers the goal, and the proof is the arm the split would have taken. The true arm is `True/qed()`. The false arm eliminates, with a zero-arm match, the sum of the facts with the negated goal — proved there by `qed`, which conversion holds to show the goal's dual — whose type reduces to `False`: `a <= b` from `2 * a <= 2 * b` scales the negated goal `b + 1 <= a` by two and leaves `2 <= 0`.
//!
//! **The absurd form.** Where the goal is itself an empty proposition, the sum of the facts is the proof, its type reducing to that proposition; where the facts refute each other without the goal, the sum is eliminated by a zero-arm match in the goal's place.
//!
//! **A product with the negated goal** is proved from the negation's proof, which holds only in the false arm of the split on the goal, so a certificate that uses the negation at all — directly or through a product — is written in the refuting form, whatever its multiplier.
//!
//! **A goal that is a disequality or an equality** is an order's wherever conversion holds it to be one, `n != 0` being `0 < n` at `Nat`, and is written as that order's is. Any other is written in the refuting form alone, its negation being no one bound the facts' sum could meet. `a != b` negated is the equation, whose two bounds `Eql/Lawful`'s law gives at `qed` in the false arm and the certificate weighs apart. `a == b` negated is the disequality, which that arm's `qed` proves and which is read as a disequality in scope is: a strict bound where reduction orders the two sides, and otherwise the two cases of a split on `a <= b`, each a combination of its own, so the split on the goal's decision stands inside each.
//!
//! **A remainder lifted out of the facts** leaves their sum over the dividend, so a goal over the remainder is not met by it and is proved in the refuting form, its negation lifted as the facts were.
//!
//! **A certificate over case splits** is written as the split on each opened guard, `b <= a` for a truncated `a - b`, with each arm's proof over the facts that case adds. One over what every case states opens none: `a - b <= a` and `a <= b + (a - b)` are facts as they stand, and the combination that weighs them is written as one over the facts is.
//!
//! **The carrier of a sum** is `Int` where the goal or any fact it sums is at `Int`, and `Nat` otherwise. A `Nat` fact enters an `Int` sum as its sides widened, the proposition conversion aligns it with. `Nat` addition never truncates, so a `Nat` sum is exact.

use {
    super::{
        Certificate, Disjunction, Fact, Facts, Split, Target, add, eliminate, global, in_scope,
        literal, multiply, order, qed, solved, split,
    },
    crate::{Context, answered_guard},
    curios_algebra::{Carrier, Operation},
    curios_common::{Plicity, recurse},
    curios_core::{Build, Intrinsic, Subterm, Term},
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

/// The proof of the disjunction `tree`, from `last`, a proof of its last side written where every other side fails: a split on each other side in turn, left to right, whose arm where the side holds proves the disjunction from it by `or/of_first` and `or/of_second` up the tree, and whose arm where it fails holds the next split, the last of them holding `last`.
pub fn disjoined(context: &mut Context, tree: &Disjunction, last: Lowered) -> Lowered {
    match tree {
        Disjunction::Side(_) => last,
        Disjunction::Or { left, right, .. } => {
            let (first, second) = (left.decision().clone(), right.decision().clone());
            let fails = Lowered::apply(
                global(context.syntax().entailment.or_second),
                [
                    embed(&first),
                    embed(&second),
                    recurse(|| disjoined(context, right, last)),
                ],
            );
            let or_first = context.syntax().entailment.or_first;
            each_side(
                context,
                left,
                &|proof: Lowered| {
                    Lowered::apply(global(or_first), [embed(&first), embed(&second), proof])
                },
                fails,
            )
        }
    }
}

/// `holds` of a proof of `tree` where one of its sides holds, split on each side left to right, and `fails` where every side fails.
fn each_side(
    context: &mut Context,
    tree: &Disjunction,
    holds: &dyn Fn(Lowered) -> Lowered,
    fails: Lowered,
) -> Lowered {
    match tree {
        Disjunction::Side(side) => {
            let qed = qed(context);
            split(context, side, fails, holds(qed))
        }
        Disjunction::Or { left, right, .. } => {
            let entailment = context.syntax().entailment;
            let (first, second) = (left.decision().clone(), right.decision().clone());
            let (or_first, or_second) = (entailment.or_first, entailment.or_second);
            let by_second = |proof: Lowered| {
                holds(Lowered::apply(
                    global(or_second),
                    [embed(&first), embed(&second), proof],
                ))
            };
            let fails = recurse(|| each_side(context, right, &by_second, fails));
            let by_first = |proof: Lowered| {
                holds(Lowered::apply(
                    global(or_first),
                    [embed(&first), embed(&second), proof],
                ))
            };
            recurse(|| each_side(context, left, &by_first, fails))
        }
    }
}

/// The proof `certificate` stands for over `facts`, the goal where there is one, and what its negation states.
pub fn write(
    context: &mut Context,
    facts: &Facts,
    goal: Option<&Target>,
    negated: &[Fact],
    certificate: &Certificate,
) -> Written {
    let lifted = goal.is_some_and(|goal| facts.lifted_over(&goal.form));
    let asked = goal
        .and_then(|goal| solved(context, &goal.decision).ok())
        .filter(|asked| {
            matches!(&**asked, Subterm::Intrinsic(operation) if !matches!(operation, Intrinsic::Bool(_)))
        });
    let case = Case {
        goal,
        negated,
        common: facts.common(),
        lifted,
        asked,
    };
    let mut arms = Vec::new();
    match case.write(
        context,
        facts.facts().to_vec(),
        facts.splits(),
        certificate,
        &mut arms,
    ) {
        Some(proof) => Written::Proof(proof),
        None => Written::Unwritten,
    }
}

/// What every case of a certificate is written against.
struct Case<'a> {
    goal: Option<&'a Target>,
    negated: &'a [Fact],
    /// What every case of the splits states, which a combination over no case may weigh.
    common: &'a [Fact],
    /// Whether the goal holds a remainder the facts were lifted over, which their sum does not meet.
    lifted: bool,
    /// The goal's decision as reduction leaves it, by which an enclosing arm that decides it is told, as [`Split::asked`] tells a split.
    asked: Option<Term>,
}

impl Case<'_> {
    /// The proof of one case, over `facts`, the splits its path has not opened in `splits`: a split on the next one's guard, its arms each over its own facts, where the certificate opened it. `arms` is each split its path did open, by its guard as reduction leaves it, beside the case it took.
    fn write(
        &self,
        context: &mut Context,
        facts: Vec<Fact>,
        splits: &[Split],
        certificate: &Certificate,
        arms: &mut Vec<(Term, bool)>,
    ) -> Option<Lowered> {
        match certificate {
            Certificate::Leaf(multipliers) => self.leaf(context, &facts, multipliers, arms),
            Certificate::Common(multipliers) => {
                let facts = facts.into_iter().chain(self.common.iter().cloned());
                self.leaf(context, &facts.collect::<Vec<_>>(), multipliers, arms)
            }
            Certificate::Split { holds, fails } => {
                let (opened, later) = splits.split_first()?;
                let with = |extra: &[Fact]| facts.iter().chain(extra).cloned().collect::<Vec<_>>();
                let depth = arms.len();
                arms.extend(opened.asked().map(|key| (key.clone(), true)));
                let holds = self.write(context, with(opened.holds()), later, holds, arms)?;
                arms.truncate(depth);
                arms.extend(opened.asked().map(|key| (key.clone(), false)));
                let fails = self.write(context, with(opened.fails()), later, fails, arms)?;
                arms.truncate(depth);
                Some(split(context, opened.guard(), fails, holds))
            }
        }
    }

    /// What an arm the leaf stands in says of the goal's decision, `arms` being the splits its path opened: where one's guard is the goal's comparison or its negation, the arm's refinement answers the goal, and a split on it there would have a case no value reaches.
    fn decided(&self, context: &mut Context, arms: &[(Term, bool)]) -> Option<bool> {
        let asked = self.asked.as_ref()?;
        arms.iter().find_map(|(key, taken)| {
            let said = answered_guard(context, asked, key).ok().flatten()?;
            Some(said == *taken)
        })
    }

    /// The proof one combination stands for: `multipliers` over `facts`, the negation's last, under the splits `arms` says its path opened.
    fn leaf(
        &self,
        context: &mut Context,
        facts: &[Fact],
        multipliers: &[Natural],
        arms: &[(Term, bool)],
    ) -> Option<Lowered> {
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
            // The goal is empty, and the facts' sum is a proof of it.
            return sum(context, carrier, &used, none);
        };
        // The facts refute each other without the goal.
        if negations.is_empty() && !through_goal {
            return sum(context, carrier, &used, none).map(|refuted| eliminate(context, refuted));
        }
        let direct = matches!(goal.relation, Operation::Less | Operation::AtMost)
            && matches!(negations.as_slice(), [(_, weight)] if **weight == Natural::from(1u32))
            && !through_goal
            && !self.lifted;
        if direct {
            return sum(context, carrier, &used, slack(&used, goal));
        }
        let with_goal = used.into_iter().chain(negations).collect::<Vec<_>>();
        let decided = self.decided(context, arms);
        sum(context, carrier, &with_goal, none).map(|refuted| match decided {
            // An enclosing arm decides the goal: its refinement proves it, or the negation `qed` proves there.
            Some(true) => qed(context),
            Some(false) => eliminate(context, refuted),
            None => {
                let false_arm = eliminate(context, refuted);
                // Computed first: `split` borrows the context mutably, and so would an argument written in the same call.
                let true_arm = qed(context);
                split(context, &goal.decision, false_arm, true_arm)
            }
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

/// The weighted sum of `used` at `carrier`, closed by the literal fact `0 <= slack` where the slack is positive: a proof of `Le(L, R)` whose `L - R` is the weighted sum of the facts' forms, less the slack.
fn sum(
    context: &Context,
    carrier: Carrier,
    used: &[(&Fact, &Natural)],
    slack: Integer,
) -> Option<Lowered> {
    let order = order(context, carrier);
    let scaling = used
        .iter()
        .any(|(_, weight)| **weight != Natural::from(1u32));
    let names = match scaling {
        true => vec![order.add, order.scale],
        false => vec![order.add],
    };
    if !in_scope(context, &names) {
        return None;
    }

    let mut terms = used
        .iter()
        .map(|(fact, weight)| scaled(context, carrier, fact, weight))
        .collect::<Vec<_>>();
    if slack > Integer::from(0) {
        terms.push((
            literal(carrier, 0u32),
            literal(carrier, slack.magnitude()),
            qed(context),
        ));
    }

    let (_, _, proof) = terms.into_iter().reduce(
        |(left, right, proof), (next_left, next_right, next_proof)| {
            let summed = Lowered::apply_marked(
                global(order.add),
                [
                    (Plicity::Implicit, embed(&left)),
                    (Plicity::Implicit, embed(&right)),
                    (Plicity::Implicit, embed(&next_left)),
                    (Plicity::Implicit, embed(&next_right)),
                    (Plicity::Explicit, proof),
                    (Plicity::Explicit, next_proof),
                ],
            );
            (
                add(carrier, left, next_left),
                add(carrier, right, next_right),
                summed,
            )
        },
    )?;
    Some(proof)
}

/// One fact at `carrier`, scaled by `weight`: its sides — widened where the fact is at `Nat` and the sum at `Int` — and its proof.
fn scaled(
    context: &Context,
    carrier: Carrier,
    fact: &Fact,
    weight: &Natural,
) -> (Term, Term, Lowered) {
    let (left, right) = fact.sides_at(carrier);
    if *weight == Natural::from(1u32) {
        return (left, right, fact.proof.clone());
    }

    let k = literal(carrier, weight.clone());
    let mut arguments = vec![
        (Plicity::Implicit, embed(&left)),
        (Plicity::Implicit, embed(&right)),
        (Plicity::Explicit, embed(&k)),
        (Plicity::Explicit, fact.proof.clone()),
    ];
    // `Int`'s scaling asks that the factor is not negative, which conversion decides of a literal.
    if carrier == Carrier::Integer {
        arguments.push((Plicity::Explicit, qed(context)));
    }
    let proof = Lowered::apply_marked(global(order(context, carrier).scale), arguments);
    (
        multiply(carrier, left, k.clone()),
        multiply(carrier, right, k),
        proof,
    )
}
