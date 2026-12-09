//! Case equations inside an arm: what they answer, and how far out of their scope a remembered reduct may travel.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::test_support::*,
    curios_common::{Qualifier, fill},
    curios_core::{Cost, Exhaustion, Global, Reducer, Term, UniverseContext},
};

/// A case equation lives exactly as long as its arm.
///
/// Every arm rule brackets its work in `mark`/`retract`, and the reducer consults these at stuck heads — so an equation outliving its bracket is a definitional equality between two terms that are not equal, applied to everything checked after it. The bracket is a truncation to a recorded length; this is what holds it to that.
#[test]
fn a_case_equation_does_not_outlive_its_scope() {
    let mut certifier = certifier();
    // Local-free scrutinees are deliberately not recorded, so the key has to mention a local.
    let [stuck] = under(&mut certifier, "n: #NatType", "n,");

    certifier.scoped(|certifier| {
        certifier
            .refine(stuck.clone(), term("0"))
            .expect("the equation records");
        assert_eq!(certifier.refinement_of(&stuck), Some(term("0")));
    });
    assert_eq!(certifier.refinement_of(&stuck), None);
}

/// An arm's case equation reaches the reduct and not the table.
///
/// This is the load-bearing half of the memos' first invariant, and it is a claim held in one component about another: the tables that outlive an arm hold only *local-free* terms, while [`Scope::refine`](super::super::Scope) records only a *local-bearing* scrutinee, so the two sets are disjoint and no remembered reduct that outlives an arm can rest on an equation it retracted — and the local-bearing tables, which may, are cleared with it. `curios-prelude`'s `memo_parity_in` averages the whole prelude rather than aiming at the interlock — coverage by corpus, the standard the soundness board declines to accept elsewhere — so this aims at it.
///
/// Both terms are needed and they check different halves. The open one is the equation's subject: inside the arm it reduces to `1` where nothing outside makes it anything but stuck, so the retraction has something to fail to survive — without that inequality the assertion below would hold of a certifier that had never refined anything. The closed one is the other half: no equation answers it, so the machine takes it inside the arm as it does outside, and the outside call is served by the table entry the inside run stored. Both have to reach the same value as a certifier that never entered the arm at all, which is what `control` is.
///
/// The whole sequence then runs again with the memos off, which is the parity half: with nothing remembered, an equation that leaked into a table cannot leak, so the two certifiers agreeing on all four reducts is the property `memo_parity_in` asserts over the prelude, asked here of terms chosen to reach the gate.
///
/// Mutation-checked: dropping the clear of the local-bearing tables at `Certifier::scoped`'s retract remembers the arm's answer for the open term under the `local_forced` table, and the outside reduction hands back `1` where the stuck successor of `n` is what the term reduces to — failing at the retraction assertion below and leaving the closed half green. The other direction, an entry from before the arm answering inside it, is `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under`'s.
#[test]
fn a_case_equation_reaches_the_reduct_and_not_the_memos() {
    let mut cached = certifier();
    let [inside_open, inside_closed, outside_open, outside_closed] = across_an_arm(&mut cached);

    // The control: the same two terms under a certifier that never assumed an equation, which is what both outside reducts have to be. Its `n` is the first local it opens, as the arm's is.
    let mut control = certifier();
    let [open] = under(&mut control, "n: #NatType", "#NatAdd(n, 1),");
    let untouched_open = control.reduce_forced(open).expect("reduces");
    let untouched_closed = control.reduce_forced(chain(8)).expect("reduces");

    assert_eq!(inside_open, term("1"), "the equation answers the open term");
    assert_ne!(
        inside_open, untouched_open,
        "the equation has to change the open term, or the retraction below proves nothing"
    );
    assert_eq!(
        outside_open, untouched_open,
        "the arm's answer did not outlive the arm"
    );
    assert_eq!(
        inside_closed, untouched_closed,
        "the strategy and the machine agree on the closed term across the gate between them"
    );
    assert_eq!(outside_closed, untouched_closed);

    let mut uncached = Certifier::uncached(1_000_000, SYNTAX);

    assert_eq!(
        across_an_arm(&mut uncached),
        [inside_open, inside_closed, outside_open, outside_closed],
        "the memos changed no reduct on either side of the arm"
    );
}

/// The same interlock from the other side, which a local-bearing memo raises: a stuck reduct remembered *before* an arm must not answer inside it, where an equation has since made the term something else — and the arm's answer, remembered inside, must not answer after it.
///
/// This is the fixture for the rule that a local-bearing reduct lives exactly as long as the set of equations in force: `Memos::begin_equations` clears the local tables where an equation is assumed, where it is retracted, and around a settlement. The open term is reduced before the arm, inside it, and after it; the first and third are the stuck successor and the second is `1`, and the uncached certifier agrees on all three. Mutation-checked: dropping the clear at `Certifier::refine` answers the inside reduction from the entry the outside one stored, and the middle assertion is what sees it.
#[test]
fn a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under() {
    let sequence = |certifier: &mut Certifier| {
        let [n, open] = under(certifier, "n: #NatType", "n, #NatAdd(n, 1)");

        let before = certifier.reduce_forced(open.clone()).expect("reduces");
        let inside = certifier.scoped(|certifier| {
            certifier
                .refine(n, term("0"))
                .expect("the equation records");
            certifier.reduce_forced(open.clone()).expect("reduces")
        });
        let after = certifier.reduce_forced(open).expect("reduces");

        [before, inside, after]
    };

    let mut cached = certifier();
    let [before, inside, after] = sequence(&mut cached);

    assert_ne!(
        before, inside,
        "the equation has to change the open term, or the assertions below prove nothing"
    );
    assert_eq!(
        inside,
        term("1"),
        "the equation answers inside the arm, whatever was remembered before it"
    );
    assert_eq!(after, before, "and its answer does not outlive it");

    let mut uncached = Certifier::uncached(1_000_000, SYNTAX);
    assert_eq!(
        sequence(&mut uncached),
        [before, inside, after],
        "the memos changed no reduct on any side of the arm"
    );
}

/// A quotient whose only local is the proof of its bound names a local, and its reduct lives as such a term's does: an equation answers it inside its arm alone. A fold reads no proof, so `6 / 2` under the proof `p` folds to `3` as it does under any proof, and only the free-variable walk, which hands the proof of a bound out beside the operands (`Intrinsic::for_each_operand`), says the term is not local-free. Counted local-free, it would take the closed machine, file its reduct in the tables that live the declaration and record no equation, so the arm's `0` would never be its answer.
///
/// The quotient is reduced before the arm, inside it and after it, as `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under` reduces its open term, and the uncached certifier agrees on all three. Mutation-checked: with `Intrinsic::for_each_operand` handing a bound's proof to no reader, the quotient reads `3` inside the arm and the assertion on `inside` is what sees it; the same mutation fails six of `certifier::infer`'s intrinsic and signature tests, where `operands` comes up one short of its row.
#[test]
fn a_quotient_naming_a_local_only_in_its_bound_is_refined_within_its_arm_alone() {
    let sequence = |certifier: &mut Certifier| {
        let [quotient] = under(certifier, "bound: Prop, p: bound", "#NatDiv(6, 2, p),");

        let before = certifier.reduce_forced(quotient.clone()).expect("reduces");
        let inside = certifier.scoped(|certifier| {
            certifier
                .refine(quotient.clone(), term("0"))
                .expect("the equation records");
            certifier.reduce_forced(quotient.clone()).expect("reduces")
        });
        let after = certifier.reduce_forced(quotient).expect("reduces");

        [before, inside, after]
    };

    let mut cached = certifier();
    let [before, inside, after] = sequence(&mut cached);

    assert_eq!(before, term("3"), "a fold reads no proof");
    assert_eq!(
        inside,
        term("0"),
        "the proof's local makes the quotient a term an equation answers"
    );
    assert_eq!(after, before, "and its answer does not outlive the arm");

    let mut uncached = Certifier::uncached(1_000_000, SYNTAX);
    assert_eq!(
        sequence(&mut uncached),
        [before, inside, after],
        "the memos changed no reduct on any side of the arm"
    );
}

/// A local-bearing term is remembered for as long as the equations in force stand: the second reduction within a declaration spends nothing, exactly as a closed term's does. Without it, the web of definitions an index inversion forces — each naming the one before it twice, a local in every one — would be re-derived `2^n` times.
#[test]
fn a_local_bearing_reduct_is_a_free_hit_within_its_span() {
    let mut certifier = certifier();
    let [open] = under(
        &mut certifier,
        "n: #NatType",
        &fill!("#NatAdd(${chain}, n),", chain = added("0", 64)),
    );

    let first = spent(&mut certifier, open.clone());
    let second = spent(&mut certifier, open);

    assert!(first > 1, "the first reduction does the work");
    assert_eq!(second, 0, "the second is remembered");
}

/// The probe before decomposition is what makes an equation's answer independent of affording the reduction it spares.
///
/// The key is stored as written — the shape `assume_case_value`'s error path records, and the shape whose folding the early ask exists to spare — over an accumulation this budget cannot fold. The subject answers the case value in one step; the control differs from it only in never assuming the equation, and exhausts on the same term under the same budget, which is the demonstration that the subject's answer did not come from the reduction. Without the control, the assertion would hold of a budget that simply afforded the fold.
///
/// Mutation-checked against the probe points one at a time: with the ask before decomposition removed from `whnf_within`, the subject exhausted exactly as the control does, so this is the fixture that distinguishes that point; with the ask at the stuck reduct removed instead, it still passed, which is `the_two_consultation_points_answer_one_equation_alike`'s half to see.
#[test]
fn a_case_equation_answers_a_term_the_budget_cannot_reduce() {
    let budget = Cost::FRAME.get() * 4;
    let key = fill!("#NatAdd(${chain}, n),", chain = added("0", 100_000));

    let mut control = Certifier::new(budget, SYNTAX);
    let [unaffordable] = under(&mut control, "n: #NatType", &key);
    assert!(
        control
            .reduce(unaffordable)
            .is_err_and(|spent| spent.is_exhausted()),
        "the fold has to be unaffordable, or the subject's answer proves nothing"
    );

    let mut subject = Certifier::new(budget, SYNTAX);
    let [key] = under(&mut subject, "n: #NatType", &key);
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(key.clone(), term("0"))
            .expect("the equation records");
        certifier.reduce(key.clone())
    });

    assert_eq!(answered, Ok(term("0")));
}

/// `n + (30 + 34)`, over a `Nat` `n`: a written term whose inner operand folds, so its reduct is a spelling that exists only as a reduct.
const FOLDING: &str = "#NatAdd(n, #NatAdd(30, 34)),";

/// The two consultation points answer one equation alike, and the match between them is structural — universe instances included, since the key is compared as written.
///
/// The key is taken as the certifier's own reduct of a written term whose inner operand folds, so it is a spelling that exists only as a reduct: the written form can reach it through reduction alone, which is what makes the ask at the stuck value the only probe that can see it. The control certifier — the same two reductions with no equation assumed — pins the two premises the subject rests on: the key differs from the written spelling, so the two probes below genuinely take different routes to it, and the key re-reduces to itself, which is the idempotence argument for merging the points in executable form. Each certifier's `n` is the first local it opens, so the control's key is a term the subject reads.
///
/// Mutation-checked the other way around from `a_case_equation_answers_a_term_the_budget_cannot_reduce`: with the ask at the stuck reduct removed from `whnf_within`, the written probe handed back the unrefined key, so this is the fixture that distinguishes that point; with the ask before decomposition removed instead, both probes still answered, the key's own spelling being re-derived by decomposition and caught at the reduct. Neither other case-equation fixture moved under either mutation, which is why this pair exists.
#[test]
fn the_two_consultation_points_answer_one_equation_alike() {
    let mut control = certifier();
    let [written] = under(&mut control, "n: #NatType", FOLDING);
    let key = control.reduce(written.clone()).expect("reduces");
    assert_ne!(
        key, written,
        "the inner operand has to fold, or the two probes below are one probe"
    );
    assert_eq!(
        control.reduce(key.clone()),
        Ok(key.clone()),
        "a stored key is a normal form, so re-reducing it is identity"
    );

    let mut subject = certifier();
    let [written] = under(&mut subject, "n: #NatType", FOLDING);
    let (at_key, at_written) = subject.scoped(|certifier| {
        certifier
            .refine(key.clone(), term("0"))
            .expect("the equation records");

        (certifier.reduce(key.clone()), certifier.reduce(written))
    });

    assert_eq!(at_key, Ok(term("0")), "the term is the key: the early ask");
    assert_eq!(
        at_written,
        Ok(term("0")),
        "reduction reaches the key: the ask at the stuck reduct"
    );
}

/// The escalation: an equation recorded as written still answers the spelling only reduction reaches.
///
/// This is the half of the two-tier key that keeping the *written* spelling alone would lose, and losing it is not hypothetical — keying on the written form alone refuses prelude items whose decided propositions then fail to collapse to `True`. Here the subject probes with the equation's reduct, which the written spelling cannot match; the answer comes from a reduced spelling `refined_reduct` settled on demand, at the stuck-reduct probe point, because that is where a spelling reduction produced arrives.
///
/// The control fixes the premise the fixture rests on: the written form has to reduce to something else, or the probe below would hit the written spelling and this would be testing the first tier over again.
///
/// Mutation-checked three ways, all of which return the unrefined `n + 64`. Removing the escalation from `refined_reduct` leaves only the written spelling, which does not match. Narrowing `Scope::hide_refinements_from` to withhold nothing — or to withhold the equations inside the settling one but not it — makes the settlement meet its own equation at the reducer's first probe and settle the reduced spelling to the case value it was assuming, which no reduct will ever equal. None of the three moved [`a_local_free_term_is_never_refined`], [`a_case_equation_reaches_the_reduct_and_not_the_memos`] or either consultation-point fixture.
#[test]
fn a_case_equation_answers_a_spelling_only_reduction_reaches() {
    let mut control = certifier();
    let [written] = under(&mut control, "n: #NatType", FOLDING);
    let reduct = control.reduce(written.clone()).expect("reduces");
    assert_ne!(
        reduct, written,
        "the inner operand has to fold, or the probe below is the written spelling's"
    );

    let mut subject = certifier();
    let [written] = under(&mut subject, "n: #NatType", FOLDING);
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(written, term("0"))
            .expect("the equation records");

        certifier.reduce(reduct.clone())
    });

    assert_eq!(answered, Ok(term("0")));
}

/// Settling an equation's reduced spelling withholds every equation assumed *inside* it, and not only the equation itself.
///
/// **This is what makes a deferred reduction mean what an eager one would.** A reduction at registration runs before the equations inside the arm exist, with the stack below it frozen; running it later has to reconstruct that view, or the reduct rests on an equation that retracts before the entry holding it does — a remembered spelling outliving its own justification.
///
/// The subject nests an inner equation over `n + 1` inside an outer one, then probes with the outer equation's true reduct — what a certifier that never assumed the inner one computes, which is what `control` is for. Reaching it means the settlement did not consult the inner equation.
///
/// Mutation-checked by leaving `Scope::keys_in_force`'s reading of the limit alone — so a nest of settlements still ends — while the two lookups skip only the equation being settled, which moves five other tests of this crate too. The inner equation then fires inside the outer's reduction, which answers `5 + 64` and settles the outer spelling to `69`, so the probe misses and the unrefined reduct comes back. The three coarser mutations recorded on [`a_case_equation_answers_a_spelling_only_reduction_reaches`] move this fixture too, and none of them separates the two halves of what withholding does; this one does. Reading no limit in either instead sends the settlement back into the entry it is already settling, until the depth allowed it is spent, which `Scope::keys_in_force`'s reading keeps it from and is not this fixture's to hold.
#[test]
fn settling_a_reduced_spelling_withholds_the_equations_inside_it() {
    let nested = "#NatAdd(n, 1), #NatAdd(#NatAdd(n, 1), #NatAdd(30, 34))";

    let mut control = certifier();
    let [_, outer] = under(&mut control, "n: #NatType", nested);
    let reduct = control.reduce(outer.clone()).expect("reduces");
    assert_ne!(
        reduct, outer,
        "the written spelling has to fold, or the probe below is the written spelling's"
    );

    let mut subject = certifier();
    let [inner, outer] = under(&mut subject, "n: #NatType", nested);
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(outer, term("0"))
            .expect("the equation records");

        certifier.scoped(|certifier| {
            certifier
                .refine(inner, term("5"))
                .expect("the equation records");

            certifier.reduce(reduct.clone())
        })
    });

    assert_eq!(answered, Ok(term("0")));
}

/// `konst`, the function answering `7` whatever it is handed.
const KONST: &str = "let /konst: (x: #NatType) -> #NatType = (x: #NatType) => 7;";

/// A local-free term is never refined, however an equation's reduced spelling settles.
///
/// **The interlock's other half, and the one the written key does not cover.** `Scope::refine` admits only a local-bearing scrutinee, so nothing an equation is *recorded* under can collide with what the evaluation memos store; a reduced spelling is whatever reduction returned, and can perfectly well be local-free. What holds the line there is `refined_reduct`'s gate: a term with no local free is not probed at all, so it cannot be answered by an equation and its remembered reduct cannot outlive the arm.
///
/// Both sides are asserted for the reason `a_case_equation_reaches_the_reduct_and_not_the_memos` asserts both: the inside reduct is what a leak would corrupt, and the outside one is what a leaked memo entry would then hand back.
///
/// Mutation-checked: dropping the gate settles `konst(n)`'s reduced spelling to `7` and refines the local-free `konst(1)` to `0`, inside the arm and — through the memo entry that reduction stores — outside it as well. It is the only mutation in this module's set that moves this fixture, it moves no other new one, and it also moves [`a_case_equation_answers_a_term_the_budget_cannot_reduce`], whose deliberately tiny budget then goes on a settlement no probe asked for.
#[test]
fn a_local_free_term_is_never_refined() {
    let mut certifier = certifier();
    declared(&mut certifier, KONST);
    let [open, closed] = under(&mut certifier, "n: #NatType", "/konst(n), /konst(1)");

    let inside = certifier.scoped(|certifier| {
        certifier
            .refine(open, term("0"))
            .expect("the equation records");

        certifier.reduce(closed.clone())
    });
    let outside = certifier.reduce(closed);

    assert_eq!(inside, Ok(term("7")), "the equation is not this term's");
    assert_eq!(
        outside,
        Ok(term("7")),
        "and nothing remembered says otherwise"
    );
}

/// A closed term remembered before an arm answers inside it as a certifier with no memo would, which is the precondition of `whnf_within` asking the memo before the equations.
///
/// The memo's declaration-lived tables hold only local-free terms, and no equation is recorded under a local-free spelling (`records_case_equation`), so an entry can never stand in for an answer an equation in force would give. The fixture asks for exactly that: `konst(1)` reduced outside, then an arm that would equate `konst(1)` with `0` were the equation recorded, and the same term asked inside it — of a caching certifier and an uncaching one, which must agree.
///
/// Mutation-checked: recording the local-free equation while keeping the order has the caching certifier answer `7` from the entry it stored outside, and the uncaching one `0` from the equation, and the assertion sees them part.
#[test]
fn a_remembered_closed_term_answers_inside_an_arm_as_an_uncached_certifier_does() {
    let sequence = |certifier: &mut Certifier| {
        // A global, as a top-level definition is: a term naming a local is local-bearing however closed it reads.
        declared(certifier, KONST);
        let closed = term("/konst(1)");

        let before = certifier.reduce(closed.clone());
        let inside = certifier.scoped(|certifier| {
            certifier
                .refine(closed.clone(), term("0"))
                .expect("asking to record a local-free equation is not an error");
            certifier.reduce(closed.clone())
        });

        [before, inside]
    };

    let cached = sequence(&mut certifier());
    let mut uncached = Certifier::uncached(1_000_000, SYNTAX);

    assert_eq!(cached, [Ok(term("7")), Ok(term("7"))]);
    assert_eq!(
        sequence(&mut uncached),
        cached,
        "the memo changed an answer inside the arm"
    );
}

/// An equation is settled again under an arm on an expression, with the arm's equation in view. The guard `match e(c) | false => k(1) | true => k(0) end`, settled where it is recorded, is the match stuck on `e(c)`; in an arm on `e(c)` at `true` it is `k(0)`, so the guard answers `k(0)` there, and `k(1)` in the arm at `false`.
///
/// Mutation-checked: with an equation's own spelling read at every height, the guard's spelling in the arm is the stuck match, and `k(0)` stays stuck.
#[test]
fn an_equation_is_settled_again_under_an_arm_on_an_expression() {
    let mut certifier = certifier();
    let [guard, key, at_true, at_false] = under(
        &mut certifier,
        "c: #NatType, e: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(1) | true => k(0) end, e(c), k(0), k(1)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier.scoped(|certifier| {
            certifier
                .refine(key.clone(), term("true"))
                .expect("the arm's equation records");
            assert_eq!(
                certifier.reduce(at_true).expect("reduces").as_bool(),
                Some(true)
            );
        });
        certifier.scoped(|certifier| {
            certifier
                .refine(key, term("false"))
                .expect("the arm's equation records");
            assert_eq!(
                certifier.reduce(at_false).expect("reduces").as_bool(),
                Some(true)
            );
        });
    });
}

/// An answer a reduced spelling gave is final. Each guard is a match on `e(c)`, so an arm on `e(c)` at `true` spells it as its `true` arm. The first is assumed `(c, c)` and spelled `(c, c)`, its own value; the other two are spelled as each other's values, `(c, d)` assumed `(d, c)` and `(d, c)` assumed `(c, d)`. A form that comes to the first value is it, and one that comes to `(c, d)` is `(d, c)`: each equation answers once, and what it answers is put to no reduced spelling. The written spellings are still asked of it: the last guard is spelled `(d, d)` and assumed `f(c)`, which is a scrutinee itself, assumed `(c, c)`, so a form that comes to `(d, d)` is `(c, c)`.
///
/// Mutation-checked: with the answer put to the reduced spellings again, the first reduction exhausts the budget; with an answer taken wherever it is another term than the form asked about, and put to them again, the first reduces and the second exhausts it; with no equation answering where it is spelled as a value, the second is `(c, d)`; with the written spellings asked only until a reduced one answers, the last is `f(c)`.
#[test]
fn an_answer_a_reduced_spelling_gave_is_put_to_none_again() {
    let mut certifier = Certifier::new(20_000, SYNTAX);
    let [
        itself,
        over,
        back,
        onward,
        named,
        key,
        comes_to_itself,
        comes_to_over,
        comes_to_onward,
        same,
        one,
        other,
    ] = under(
        &mut certifier,
        "c: #NatType, d: #NatType, e: (x: #NatType) -> #BoolType, \
         f: (x: #NatType) -> {#NatType, #NatType}",
        "#{goal = {#NatType, #NatType}} match e(c) | false => (0, 0) | true => (c, c) end, \
         #{goal = {#NatType, #NatType}} match e(c) | false => (1, 1) | true => (c, d) end, \
         #{goal = {#NatType, #NatType}} match e(c) | false => (2, 2) | true => (d, c) end, \
         #{goal = {#NatType, #NatType}} match e(c) | false => (5, 5) | true => (d, d) end, \
         f(c), \
         e(c), \
         #{goal = {#NatType, #NatType}} match e(c) | false => (3, 3) | true => (c, c) end, \
         #{goal = {#NatType, #NatType}} match e(c) | false => (4, 4) | true => (c, d) end, \
         #{goal = {#NatType, #NatType}} match e(c) | false => (6, 6) | true => (d, d) end, \
         (c, c), (c, d), (d, c)",
    );

    certifier.scoped(|certifier| {
        for (guard, value) in [
            (itself, same.clone()),
            (over, other.clone()),
            (back, one),
            (onward, named.clone()),
            (named, same.clone()),
            (key, term("true")),
        ] {
            certifier
                .refine(guard, value)
                .expect("the equation records");
        }
        assert_eq!(certifier.reduce(comes_to_itself), Ok(same.clone()));
        assert_eq!(certifier.reduce(comes_to_over), Ok(other));
        assert_eq!(certifier.reduce(comes_to_onward), Ok(same));
    });
}

/// A spelling settled again under an arm goes with the arm. The guard above is `k(0)` in the arm on `e(c)` at `true`; in the arm beside it, at `false`, which stands at the same position among the equations, it is `k(1)`, and `k(0)` is no term the guard answers.
///
/// Mutation-checked: with a retraction keeping the spellings settled again, the second arm reads the first's, and `k(0)` reduces to `true` under `e(c)` at `false`.
#[test]
fn a_spelling_settled_under_an_arm_goes_with_the_arm() {
    let mut certifier = certifier();
    let [guard, key, at_true] = under(
        &mut certifier,
        "c: #NatType, e: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(1) | true => k(0) end, e(c), k(0)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier.scoped(|certifier| {
            certifier
                .refine(key.clone(), term("true"))
                .expect("the arm's equation records");
            assert_eq!(
                certifier
                    .reduce(at_true.clone())
                    .expect("reduces")
                    .as_bool(),
                Some(true)
            );
        });
        certifier.scoped(|certifier| {
            certifier
                .refine(key, term("false"))
                .expect("the arm's equation records");
            assert_eq!(
                certifier.reduce(at_true.clone()).expect("reduces"),
                at_true,
                "the guard is `k(1)` in this arm, and `k(0)` stays stuck"
            );
        });
    });
}

/// An equation is settled again from its own spelling, never from its key. The guard `NatLe(c + 1 + … + 1, d)` folds its sums where its own spelling is settled; asked again under an arm on `e(c)`, which moves nothing of it, it walks the folded spelling, one sum, so the probe that settles both spends fewer units past the probe that settles its own than the key has sums.
///
/// Mutation-checked: with the key reduced again at the arm's height, the probe under the arm walks every sum again, past thirty units a sum.
#[test]
fn an_equation_is_settled_again_from_its_own_spelling() {
    let sums = 200;
    let binders = "c: #NatType, d: #NatType, e: (x: #NatType) -> #BoolType";
    let terms = fill!(
        "#NatLe(${key}, d), e(c), #NatLe(#NatAdd(c, ${sums}), d)",
        key = added("c", sums),
        sums,
    );

    let mut alone = certifier();
    let [guard, _, folded] = under(&mut alone, binders, &terms);
    let own = alone.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        spent(certifier, folded)
    });

    let mut certifier = certifier();
    let [guard, key, folded] = under(&mut certifier, binders, &terms);
    let again = certifier.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier.scoped(|certifier| {
            certifier
                .refine(key, term("true"))
                .expect("the arm's equation records");
            spent(certifier, folded)
        })
    });

    let past = again.saturating_sub(own);
    assert!(
        past < u64::try_from(sums).expect("a count fits"),
        "settled again for {past} units past its own spelling's {own}, over {sums} sums"
    );
}

/// A spelling is kept, not reduced, across a height whose equation answers none of the forms it asks. Under a catch-all's `n` tests `NatEql(c, k)` at `false`, the probe `NatEql(c, 0)`, which the filter admits for each and none answers, settles each test a few times, its own spelling, its first spelling again and wherever the scan reaches a height before the one below it is asked, and keeps it at every other height: twice as many spend less than five times as much. Settled again at each height, each test read every other one height down, and what the probe spent grew with the cube.
///
/// Mutation-checked: with no spelling kept, the forty tests run the fixture's certifier out of its budget.
#[test]
fn a_spelling_is_kept_across_a_height_whose_equation_answers_none_of_its_probes() {
    let few = catch_all_spent::<21>();
    let many = catch_all_spent::<41>();

    assert!(
        many < 5 * few,
        "twenty tests spent {few} units and forty {many}"
    );
}

/// A stuck form is put to no settled spelling whose threshold it does not meet. Under a catch-all's `n` tests `NatEql(c, k)` at `false`, the probe `NatEql(c, 0)` meets none of their thresholds, each test's constant being its own, so the shared rule is asked of none of them, in the probe's scan or in the test that keeps a spelling, and what the probe spends grows with the tests: twice as many spend less than two and a half times as much. Each read, it grew with their square.
///
/// Mutation-checked: with no threshold compared in the scan, or in the test that keeps a spelling, twice as many tests spend more than two and a half times as much.
#[test]
fn a_stuck_form_is_put_to_no_settled_spelling_whose_threshold_it_does_not_meet() {
    let few = catch_all_spent::<21>();
    let many = catch_all_spent::<41>();

    assert!(
        2 * many < 5 * few,
        "twenty tests spent {few} units and forty {many}"
    );
}

/// What the probe `NatEql(c, 0)` spends under `N - 1` tests `NatEql(c, k)` at `false`, recorded in one bracket as a catch-all records them.
fn catch_all_spent<const N: usize>() -> u64 {
    let mut certifier = certifier();
    let tests = (1..N)
        .map(|k| fill!("#NatEql(c, ${k})", k))
        .chain(["#NatEql(c, 0)".to_string()])
        .collect::<Vec<_>>()
        .join(", ");
    let terms: [Term; N] = under(&mut certifier, "c: #NatType", &tests);
    let (probe, tests) = terms.split_last().expect("a probe closes the terms");

    certifier.scoped(|certifier| {
        for test in tests {
            certifier
                .refine(test.clone(), term("false"))
                .expect("the test records");
        }
        spent(certifier, probe.clone())
    })
}

/// A spelling is settled again where the equation a height adds answers a form it asked. The guard `match e(c) | false => k(1) | true => k(0) end` is spelled again past an equation on `u(b)`, which moves nothing of it; one height up, an arm on `e(c)` answers the scrutinee its spelling is stuck on, so it is settled again, to `k(0)`, and answers `k(0)` there.
///
/// Mutation-checked: with every spelling kept past its first spelling again, the guard stays the stuck match under the arm on `e(c)`, and `k(0)` stays stuck.
#[test]
fn a_spelling_is_settled_again_where_the_equation_a_height_adds_answers_a_probe() {
    let mut certifier = certifier();
    let [guard, unrelated, key, at_true] = under(
        &mut certifier,
        "b: #NatType, c: #NatType, e: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType, u: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(1) | true => k(0) end, u(b), e(c), k(0)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier.scoped(|certifier| {
            certifier
                .refine(unrelated, term("true"))
                .expect("the unrelated equation records");
            assert_eq!(
                certifier.reduce(at_true.clone()).expect("reduces"),
                at_true,
                "the guard is the stuck match past an equation on `u(b)`"
            );
            certifier.scoped(|certifier| {
                certifier
                    .refine(key, term("true"))
                    .expect("the arm's equation records");
                assert_eq!(
                    certifier.reduce(at_true).expect("reduces").as_bool(),
                    Some(true)
                );
            });
        });
    });
}

/// A spelling is settled again where a spelling it reads has moved, though the equation a height adds answers none of its forms. The guard `match k(0) | false => s(2) | true => s(1) end` reads the guard `match e(c) | false => k(1) | true => k(0) end` at its scrutinee, one height down; an arm on `e(c)` moves that one to `k(0)` where it is read a height past the arm, so there the first takes its `true` arm, `s(1)`, and answers `s(1)`.
///
/// Mutation-checked: with what a spelling's stuck forms admitted left unread, the first guard is kept past the arm as the match stuck on `k(0)`, and `s(1)` stays stuck.
#[test]
fn a_spelling_is_settled_again_where_a_spelling_it_reads_has_moved() {
    let mut certifier = certifier();
    let [read, reading, unrelated, key, last, at_true] = under(
        &mut certifier,
        "b: #NatType, c: #NatType, e: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType, s: (x: #NatType) -> #BoolType, u: (x: #NatType) -> #BoolType, y: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(1) | true => k(0) end, #{goal = #BoolType} match k(0) | false => s(2) | true => s(1) end, u(b), e(c), y(b), s(1)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(read, term("true"))
            .expect("the guard read records");
        certifier.scoped(|certifier| {
            certifier
                .refine(reading, term("true"))
                .expect("the guard reading it records");
            certifier.scoped(|certifier| {
                certifier
                    .refine(unrelated, term("true"))
                    .expect("the unrelated equation records");
                certifier.scoped(|certifier| {
                    certifier
                        .refine(key, term("true"))
                        .expect("the arm's equation records");
                    assert_eq!(
                        certifier.reduce(at_true.clone()).expect("reduces"),
                        at_true,
                        "the guard read is read one height down, past no arm on `e(c)`"
                    );
                    certifier.scoped(|certifier| {
                        certifier
                            .refine(last, term("true"))
                            .expect("the last equation records");
                        assert_eq!(
                            certifier.reduce(at_true).expect("reduces").as_bool(),
                            Some(true)
                        );
                    });
                });
            });
        });
    });
}

/// An arm's own equation answers before one recorded outside it, where the two disagree: an arm no value reaches still holds its own case. Under `e(c)` at `false`, a second arm on `e(c)` at `true` reads `e(c)` as `true`.
///
/// Mutation-checked: with the equations read outermost first, the inner arm reads `false`.
#[test]
fn an_arms_own_equation_answers_before_one_recorded_outside_it() {
    let mut certifier = certifier();
    let [key] = under(
        &mut certifier,
        "c: #NatType, e: (x: #NatType) -> #BoolType",
        "e(c),",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(key.clone(), term("false"))
            .expect("the outer equation records");
        certifier.scoped(|certifier| {
            certifier
                .refine(key.clone(), term("true"))
                .expect("the arm's equation records");
            assert_eq!(
                certifier.reduce(key.clone()).expect("reduces").as_bool(),
                Some(true)
            );
        });
        assert_eq!(
            certifier.reduce(key).expect("reduces").as_bool(),
            Some(false)
        );
    });
}

/// An equation is settled again in view of every equation in force but itself, a neighbour's among them. The guard matches on `e(c)` and, in that match's `true` arm, on `r(c)`; under an arm on `r(c)` and one on `e(c)` inside it, the guard's spelling is the innermost case, which the arm on `e(c)` reaches only with the one on `r(c)` in view.
///
/// Mutation-checked: with every equation but the innermost withheld beside the guard, the spelling stops at the match on `r(c)`, and `k(0)` stays stuck.
#[test]
fn an_equation_settled_again_reads_its_neighbours() {
    let mut certifier = certifier();
    let [guard, outer, inner, fact] = under(
        &mut certifier,
        "c: #NatType, e: (x: #NatType) -> #BoolType, r: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(2) | true => #{goal = #BoolType} match r(c) | false => k(1) | true => k(0) end end, r(c), e(c), k(0)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier.scoped(|certifier| {
            certifier
                .refine(outer, term("true"))
                .expect("the outer arm's equation records");
            certifier.scoped(|certifier| {
                certifier
                    .refine(inner, term("true"))
                    .expect("the inner arm's equation records");
                assert_eq!(
                    certifier.reduce(fact).expect("reduces").as_bool(),
                    Some(true)
                );
            });
        });
    });
}

/// An arm's own equation is settled with the equations recorded outside it in view. Under `h(c) = 0`, the equation `NatLe(h(c) + 1, d) = false` settles to `NatLe(1, d)` and answers it.
///
/// Mutation-checked: with every equation withheld while one's own spelling is settled, the inner equation settles to the form as written, and `NatLe(1, d)` stays stuck.
#[test]
fn an_arms_own_equation_is_settled_with_the_equations_outside_it_in_view() {
    let mut certifier = certifier();
    let [outer, inner, folded] = under(
        &mut certifier,
        "c: #NatType, d: #NatType, h: (x: #NatType) -> #NatType",
        "h(c), #NatLe(#NatAdd(h(c), 1), d), #NatLe(1, d)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(outer, term("0"))
            .expect("the outer equation records");
        certifier.scoped(|certifier| {
            certifier
                .refine(inner, term("false"))
                .expect("the arm's equation records");

            assert_eq!(
                certifier.reduce(folded).expect("reduces").as_bool(),
                Some(false)
            );
        });
    });
}

/// A reduct that *drops* a local is still reached, which is the direction `curios_analysis::could_answer` must not be strict in.
///
/// The filter deciding whether a settlement is worth performing tests that every binder the candidate reads is one the key names, and that one-way test is the whole of what it can afford to claim: reduction may drop a local — the second projection of two, an argument a body ignores — while it can never introduce one, since it substitutes only closed definition bodies and subterms of the term it is reducing. Reading the test both ways, as "the candidate reads every local the key does", loses exactly this equation, and loses it silently: the arm simply stops refining.
///
/// `second(n, m)` mentions both binders and reduces to `m` alone, so the candidate's locals are a strict subset of the key's. That is a shape a filter tightened by one word would refuse.
///
/// Tightened that way — the candidate held to read every binder the key names — the filter leaves `/std` failing to elaborate, `/std/Int/hash` among others, so the prelude's build holds the direction before this suite runs; this fixture states it at its smallest. Relaxing the filter the other way, to admit everything, moves nothing here: it is a cost filter, and what holds it to its job is `curios`' `tests::unfolding::a_guard_over_a_web_puts_forms_over_other_binders_to_no_equation`.
#[test]
fn a_reduct_that_drops_a_local_is_still_reached() {
    let mut certifier = certifier();
    declared(
        &mut certifier,
        "let /second: (x: #NatType, y: #NatType) -> #NatType = (x: #NatType, y: #NatType) => y;",
    );
    let [written, m] = under(
        &mut certifier,
        "n: #NatType, m: #NatType",
        "/second(n, m), m",
    );

    let answered = certifier.scoped(|certifier| {
        certifier
            .refine(written, term("0"))
            .expect("the equation records");

        certifier.reduce(m)
    });

    assert_eq!(answered, Ok(term("0")));
}

/// An arm that records no equation changes nothing a remembered answer read. A scrutinee naming no local records none — and an arm on a variable substitutes its case through its body, so every match beneath it on that variable scrutinizes a literal — so what was reduced before such an arm answers inside it and after it, for nothing.
///
/// Mutation-checked: with the scoped tables cleared at every arm whether or not it recorded an equation, the reduction inside the arm is paid for again.
#[test]
fn an_arm_that_records_no_equation_leaves_what_was_remembered() {
    let mut certifier = certifier();
    let [open] = under(&mut certifier, "n: #NatType", "#NatAdd(n, 1),");

    let before = spent(&mut certifier, open.clone());
    let inside = certifier.scoped(|certifier| {
        certifier
            .refine(term("0"), term("0"))
            .expect("a literal scrutinee resolves nothing");
        spent(certifier, open.clone())
    });
    let after = spent(&mut certifier, open);

    assert!(before > 0, "the first reduction is the one that pays");
    assert_eq!(inside, 0);
    assert_eq!(after, 0);
}

/// An equation in force follows the solution an arm is checked under.
///
/// The certifier reads an arm with its case's solution substituted, so under `match f(n) < 5` a second match on `n` reads its `0` arm with `f(0) < 5` where the program wrote `f(n) < 5`, and the guard's equation, keyed on the term that names `n`, would answer nothing the arm holds — the certifier refusing a fact the elaborator, which refines `n` in a store and keeps it spelled, accepts. Restated, the equation answers the instance for as long as the arm stands, and as it was recorded once the arm is gone.
///
/// Mutation-checked three ways. With `Scope::restate` assuming nothing the instance stays stuck inside the arm. With the recorded equation left answering beside its restatement, the recorded spelling still answers there. With `Scope::retract` reviving nothing, the recorded spelling answers nothing after the arm.
#[test]
fn a_case_equation_follows_the_solution_an_arm_is_checked_under() {
    let mut certifier = certifier();
    let (locals, [written, at_zero]) = hypotheses(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> #NatType",
        "#NatLe(#NatAdd(f(n), 1), 5), #NatLe(#NatAdd(f(0), 1), 5)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(written.clone(), term("true"))
            .expect("the equation records");
        assert_eq!(
            certifier
                .reduce(at_zero.clone())
                .expect("reduces")
                .as_bool(),
            None,
            "the instance is no term the guard was written as, or the arm below proves nothing"
        );

        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(locals[0], term("0"))]);

            assert_eq!(
                certifier
                    .reduce(at_zero.clone())
                    .expect("reduces")
                    .as_bool(),
                Some(true),
                "the equation answers at the arm's solution"
            );
            assert_eq!(
                certifier.refinement_of(&written),
                None,
                "and the recorded spelling steps aside for it"
            );
        });

        assert_eq!(
            certifier
                .reduce(at_zero.clone())
                .expect("reduces")
                .as_bool(),
            None,
            "the restatement does not outlive the arm"
        );
        assert_eq!(
            certifier
                .refinement_of(&written)
                .and_then(|value| value.as_bool()),
            Some(true),
            "and the recorded equation answers again"
        );
    });
}

/// `g`, a name with a type and no body, declared in `certifier`: no text writes a definition without one, so the entry is declared as a judgment declares one before its body.
fn declare_g(certifier: &mut Certifier) {
    certifier
        .declare(
            &Global::Authored(Qualifier::from(["g"])),
            &term("(x: #NatType) -> #NatType"),
            &UniverseContext::default(),
        )
        .expect("a name is declared once");
}

/// A restated equation is recorded by the rule every equation is: one the solution leaves naming no local is not.
///
/// `g` is a name with no body and no local in it, so `g(n) < 5` at `n := 0` is local-free, and an equation about a local-free term would leave the evaluation memos an entry resting on an equation the arm's exit retracts (`curios_analysis::records_case_equation`). The instance therefore stays the stuck term it is.
#[test]
fn a_restated_equation_naming_no_local_is_not_recorded() {
    let mut certifier = certifier();
    declare_g(&mut certifier);
    let (locals, [written, at_zero]) = hypotheses(
        &mut certifier,
        "n: #NatType",
        "#NatLe(#NatAdd(/g(n), 1), 5), #NatLe(#NatAdd(/g(0), 1), 5)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(written, term("true"))
            .expect("the equation records");

        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(locals[0], term("0"))]);

            assert_eq!(
                certifier
                    .reduce(at_zero.clone())
                    .expect("reduces")
                    .as_bool(),
                None
            );
        });
    });
}

/// An equation an arm restated steps aside for the whole arm, and answers again once the arm's bracket closes: where the restatement names no local and is not recorded, so the equation stack stands where it stood, a bracket the arm opens after binding its solution — a lambda, a `let`, an inner arm — revives nothing as it closes.
///
/// Filed against the equation stack's depth, the restatement was revived by the first bracket the arm closed, its mark being that same depth, and `g(n) < 5` answered inside the arm, where `n` is bound by value.
#[test]
fn a_restated_equation_steps_aside_until_its_arm_closes() {
    let mut certifier = certifier();
    declare_g(&mut certifier);
    let (locals, [written]) = hypotheses(
        &mut certifier,
        "n: #NatType",
        "#NatLe(#NatAdd(/g(n), 1), 5),",
    );
    let (n, z) = (locals[0], certifier.fresh(Some("z")));

    certifier.scoped(|certifier| {
        certifier
            .refine(written.clone(), term("true"))
            .expect("the equation records");

        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(n, term("0"))]);
            certifier.bind(&n, &term("#NatType"), &term("0"), false);

            certifier.scoped(|certifier| certifier.assume(&z, &term("#NatType")));
            assert_eq!(
                certifier.refinement_of(&written),
                None,
                "inside the arm, past a bracket it closed, the recorded equation stands aside"
            );
        });

        assert_eq!(
            certifier
                .refinement_of(&written)
                .and_then(|value| value.as_bool()),
            Some(true),
            "and once the arm closes it answers again"
        );
    });
}

/// A reduct taken under an arm's binding does not outlive the types the binding re-assumed its locals at. Binding `b` to `true`, as the arm of a `match b` at `true` does, records no equation and re-assumes `f : (z: D(b)) -> Nat` and `p`, `q : D(b)` at `D(true)`, where `D(b)` is `match b | false => Nat | true => {}`: there `{}` has one inhabitant, `f(p)` and `f(q)` are one atom, and `f(p) + f(q) == f(p) + f(p)` folds to `true`. Before the binding and after it the type is stuck and the comparison stands, with the memos on as with them off.
///
/// Mutation-checked: with `Scope::retract` reading no re-typing where it retracts the shadow of a binder that stands for nothing, the arm's `true` answers after it.
#[test]
fn a_remembered_reduct_does_not_outlive_the_types_a_binding_re_assumed_its_locals_at() {
    let sequence = |mut certifier: Certifier| {
        let (locals, [compared]) = hypotheses(
            &mut certifier,
            &fill!(
                "b: #BoolType, f: (z: ${shaped}) -> #NatType, p: ${shaped}, q: ${shaped}",
                shaped = "#{goal = Type} match b | false => #NatType | true => {} end"
            ),
            "#NatEql(#NatAdd(f(p), f(q)), #NatAdd(f(p), f(p))),",
        );
        let decided = |certifier: &mut Certifier| {
            certifier
                .reduce_forced(compared.clone())
                .map(|reduct| reduct.as_bool())
        };

        let before = decided(&mut certifier);
        let inside = certifier.scoped(|certifier| {
            certifier.bind(&locals[0], &term("#BoolType"), &term("true"), false);
            decided(certifier)
        });
        let after = decided(&mut certifier);

        [before, inside, after]
    };

    let cached = sequence(certifier());

    assert_eq!(cached, [Ok(None), Ok(Some(true)), Ok(None)]);
    assert_eq!(cached, sequence(Certifier::uncached(1_000_000, SYNTAX)));
}

/// What an equation's reduced spelling answers with is folded over its atoms as conversion classes them, as any stuck form is: the answer is put to no reduced spelling again, and a fold is none. [`FOLDING`] is assumed `NatEql(h(a + b), h(b + a))`, whose sides conversion holds one. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with no fold taken once a reduced spelling has answered, the comparison stays stuck.
#[test]
fn what_a_reduced_spelling_answers_is_folded_over_classed_atoms() {
    let binders = "n: #NatType, a: #NatType, b: #NatType, h: (x: #NatType) -> #NatType";
    let mut control = certifier();
    let [written] = under(&mut control, binders, FOLDING);
    let reduct = control.reduce(written.clone()).expect("reduces");
    assert_ne!(
        reduct, written,
        "the written spelling has to fold, or the probe below is the written spelling's"
    );

    let mut subject = certifier();
    let [answer, written] = under(
        &mut subject,
        binders,
        &fill!(
            "#NatEql(h(#NatAdd(a, b)), h(#NatAdd(b, a))), ${folding}",
            folding = FOLDING
        ),
    );
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(written, answer)
            .expect("the equation records");

        certifier.reduce(reduct.clone())
    });

    assert_eq!(answered, Ok(term("true")));
}

/// What an equation's reduced spelling answers with is asked about as written where reduction stops at it, though it is put to no reduced spelling again. [`FOLDING`] is assumed `NatLe((0 + a) + 1, b)`, which is no key and folds to the key `NatLe(Succ(1, a), b)`, assumed `true`, only where reduction stops. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with the written spellings not asked where reduction stops, the comparison it folds to stays stuck.
#[test]
fn what_a_reduced_spelling_answers_is_asked_about_as_written_where_it_stops() {
    let binders = "n: #NatType, a: #NatType, b: #NatType";
    let mut control = certifier();
    let [written] = under(&mut control, binders, FOLDING);
    let reduct = control.reduce(written.clone()).expect("reduces");
    assert_ne!(
        reduct, written,
        "the written spelling has to fold, or the probe below is the written spelling's"
    );

    let mut subject = certifier();
    let [answer, guard, written] = under(
        &mut subject,
        binders,
        &fill!(
            "#NatLe(#NatAdd(#NatAdd(0, a), 1), b), #NatLe(#Nat(Succ(1, a)), b), ${folding}",
            folding = FOLDING
        ),
    );
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier
            .refine(written, answer)
            .expect("the equation records");

        certifier.reduce(reduct.clone())
    });

    assert_eq!(answered, Ok(term("true")));
}

/// An equation on a projection follows the solution an arm is checked under, as one on a call does: under `f(n).0` assumed `3`, an arm that solves `n` to `0` holds `f(0).0`. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with an equation on a projection not restated, `f(0).0` stays stuck under the arm.
#[test]
fn a_projections_equation_follows_the_solution_an_arm_is_checked_under() {
    let mut certifier = certifier();
    let (locals, [written, at_zero]) = hypotheses(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> #NatType",
        "(f(n)).0, (f(0)).0",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(written, term("3"))
            .expect("the equation records");
        assert_ne!(
            certifier.reduce(at_zero.clone()),
            Ok(term("3")),
            "the instance is no term the arm was written on, or the arm below proves nothing"
        );

        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(locals[0], term("0"))]);
            assert_eq!(certifier.reduce(at_zero.clone()), Ok(term("3")));
        });
    });
}

/// An equation on a projection answers a projection of another spelling of its base, which conversion holds one with it. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with no projection put to a reduced spelling, `f(n + 0).0` stays stuck.
#[test]
fn a_projections_equation_answers_another_spelling_of_its_base() {
    let mut certifier = certifier();
    let [written, respelled] = under(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> #NatType",
        "(f(n)).0, (f(#NatAdd(n, 0))).0",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(written, term("3"))
            .expect("the equation records");
        assert_eq!(certifier.reduce(respelled.clone()), Ok(term("3")));
    });
}

/// An equation's filter reads with no equation on a projection in force. Under `p(n).0` assumed `0` and then `f(b)` assumed `1`, the form `f(b + p(n).0 * c)` names `c` to the filter, which drops it only by the first, so the second is not asked of it. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with the filter reading under the equation on `p(n).0`, the form is answered `1`.
#[test]
fn an_equations_filter_reads_with_no_projections_equation_in_force() {
    let mut certifier = certifier();
    let [projection, call, form] = under(
        &mut certifier,
        "n: #NatType, b: #NatType, c: #NatType, p: (x: #NatType) -> #NatType, f: (x: #NatType) -> #NatType",
        "(p(n)).0, f(b), f(#NatAdd(b, #NatMul((p(n)).0, c)))",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(projection, term("0"))
            .expect("the outer equation records");
        certifier.scoped(|certifier| {
            certifier
                .refine(call, term("1"))
                .expect("the inner equation records");
            assert_ne!(certifier.reduce(form.clone()), Ok(term("1")));
        });
    });
}

/// An equation on a projection that an arm's solution leaves naming no local is not recorded, as none is: under `v.0` assumed `5`, an arm that solves `v` to `(3, 4)` reads `(3, 4).0`, which computes. The elaborator's `reduce::refinement_tests` holds this proposition under this name, where the variable stays spelled.
///
/// Mutation-checked two ways. With the equation not restated, `v.0` still answers `5`. With an equation on a projection recorded whatever it names, `(3, 4).0` answers `5`.
#[test]
fn a_projections_equation_an_arm_closes_is_not_in_force() {
    let mut certifier = certifier();
    let (locals, [written, solution, closed]) =
        hypotheses(&mut certifier, "v: #NatType", "(v).0, (3, 4), ((3, 4)).0");

    certifier.scoped(|certifier| {
        certifier
            .refine(written.clone(), term("5"))
            .expect("the equation records");
        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(locals[0], solution.clone())]);
            assert_eq!(certifier.reduce(closed.clone()), Ok(term("3")));
            for spelling in [&written, &closed] {
                assert_eq!(certifier.refinement_of(spelling), None);
            }
        });
    });
}

/// An equation on a projection answers before the base is reduced, as [`a_case_equation_answers_a_term_the_budget_cannot_reduce`] holds of a call. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
///
/// Mutation-checked: with no projection asked about before it is taken apart, the subject is exhausted as the control is.
#[test]
fn a_projections_equation_answers_a_term_the_budget_cannot_reduce() {
    let budget = Cost::FRAME.get() * 4;
    let projection = fill!("(#NatAdd(${chain}, n)).0,", chain = added("0", 100_000));

    let mut control = Certifier::new(budget, SYNTAX);
    let [unaffordable] = under(&mut control, "n: #NatType", &projection);
    assert!(
        control
            .reduce(unaffordable)
            .is_err_and(|spent| spent.is_exhausted()),
        "the base has to be unaffordable, or the subject's answer proves nothing"
    );

    let mut subject = Certifier::new(budget, SYNTAX);
    let [projection] = under(&mut subject, "n: #NatType", &projection);
    let answered = subject.scoped(|certifier| {
        certifier
            .refine(projection.clone(), term("3"))
            .expect("the equation records");
        certifier.reduce(projection.clone())
    });

    assert_eq!(answered, Ok(term("3")));
}

/// A frame's newest equation is asked before an older one is settled for the probe. Under `n < 20` and then `(n, 0).0`, recorded in one bracket, the probe `n` is the newer one's reduced spelling and nothing the older one answers, and it leaves the older one unsettled at the height in view. The probe is a local because a form's parts are probes of their own, and one that nothing answers settles every equation its filter admits. The elaborator's `reduce::settlement_tests` holds this proposition under this name.
///
/// Mutation-checked: with the oldest unsettled equation settled first, the older one is settled.
#[test]
fn a_frames_newest_equation_answers_before_an_older_one_is_settled() {
    let mut certifier = certifier();
    let [older, newer, probe] = under(
        &mut certifier,
        "n: #NatType",
        "#NatLe(#NatAdd(n, 1), 20), ((n, 0)).0, n",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(older, term("true"))
            .expect("the older equation records");
        certifier
            .refine(newer, term("3"))
            .expect("the newer equation records");

        assert_eq!(
            certifier.reduce(probe.clone()),
            Ok(term("3")),
            "the newer equation answers the probe"
        );
        assert!(
            certifier.scope.again(0, 2, false).is_none(),
            "and the older one is not settled for it"
        );
    });
}

/// A settlement settles, at the height in view, its own equation and no other but the newest. Each of three equations is a match on `e(c)`, over `k`, `s` and `y`, oldest first, and the probe `k(0)` is admitted for the first alone. Settling that one again reduces `e(c)`, which is put to the other two one height down, where each reads its own spelling; at the height in view the newest reads its own still, and the one between them another. So a scan that read that one before this settlement reads it as it stands. The elaborator's `reduce::settlement_tests` holds this proposition under this name.
///
/// Mutation-checked: with an equation withheld alone leaving the height as it is, the one between is settled at three.
#[test]
fn a_settlement_settles_only_itself_and_the_newest_at_the_height_in_view() {
    let mut certifier = certifier();
    let [oldest, between, newest, probe] = under(
        &mut certifier,
        "c: #NatType, e: (x: #NatType) -> #BoolType, k: (x: #NatType) -> #BoolType, s: (x: #NatType) -> #BoolType, y: (x: #NatType) -> #BoolType",
        "#{goal = #BoolType} match e(c) | false => k(1) | true => k(0) end, \
         #{goal = #BoolType} match e(c) | false => s(1) | true => s(0) end, \
         #{goal = #BoolType} match e(c) | false => y(1) | true => y(0) end, \
         k(0)",
    );

    certifier.scoped(|certifier| {
        for guard in [oldest, between, newest] {
            certifier
                .refine(guard, term("true"))
                .expect("the equation records");
        }

        assert_eq!(certifier.reduce(probe.clone()), Ok(probe));
        let scope = &certifier.scope;
        assert!(
            scope.again(0, 3, false).is_some(),
            "the probe settles the oldest"
        );
        assert!(
            scope.own_reduct(1, false).is_some() && scope.own_reduct(2, false).is_some(),
            "and that settlement settles the other two's own spellings"
        );
        assert!(
            scope.again(1, 3, false).is_none(),
            "of which the height in view, three, reads the newest's alone"
        );
    });
}
