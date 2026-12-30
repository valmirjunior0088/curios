//! Case equations inside an arm: what they answer, and how far out of their scope a remembered reduct may travel.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_common::{Authored, fill},
    curios_core::{Cost, Exhaustion, Global, Reducer, Term, Totality, UniverseContext},
};

/// A case equation lives exactly as long as its arm.
///
/// Every arm rule brackets its work in `mark`/`retract`, and the reducer consults these at stuck heads — so an equation outliving its bracket is a definitional equality between two terms that are not equal, applied to everything checked after it. The bracket is a truncation to a recorded length; this is what holds it to that.
#[test]
fn a_case_equation_does_not_outlive_its_scope() {
    let mut certifier = certifier();
    // A scrutinee that names neither a local nor a loop is deliberately not recorded, so the key mentions a local.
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
/// This is the load-bearing half of the memos' first invariant, and it is a claim held in one component about another: the tables that outlive an arm hold only the *declaration's* terms, while [`Scope::refine`](super::super::Scope) records only a scrutinee that names a local or a loop, which is the *scope's* while its equation stands, so the two sets are disjoint and no remembered reduct that outlives an arm can rest on an equation it retracted — and the scope's tables, which may, are cleared with it. `curios-prelude`'s `memo_parity_in` averages the whole prelude rather than aiming at the interlock — coverage by corpus, the standard the soundness board declines to accept elsewhere — so this aims at it.
///
/// Both terms are needed and they check different halves. The open one is the equation's subject: inside the arm it reduces to `1` where nothing outside makes it anything but stuck, so the retraction has something to fail to survive — without that inequality the assertion below would hold of a certifier that had never refined anything. The closed one is the other half: no equation answers it, so the machine takes it inside the arm as it does outside, and the outside call is served by the table entry the inside run stored. Both have to reach the same value as a certifier that never entered the arm at all, which is what `control` is.
///
/// The whole sequence then runs again with the memos off, which is the parity half: with nothing remembered, an equation that leaked into a table cannot leak, so the two certifiers agreeing on all four reducts is the property `memo_parity_in` asserts over the prelude, asked here of terms chosen to reach the gate.
///
/// An entry from before the arm answering inside it is `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under`'s.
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

    let mut uncached = Certifier::uncached(1_000_000);

    assert_eq!(
        across_an_arm(&mut uncached),
        [inside_open, inside_closed, outside_open, outside_closed],
        "the memos changed no reduct on either side of the arm"
    );
}

/// The same interlock from the other side, which a local-bearing memo raises: a stuck reduct remembered *before* an arm must not answer inside it, where an equation has since made the term something else — and the arm's answer, remembered inside, must not answer after it.
///
/// This is the fixture for the rule that a local-bearing reduct lives exactly as long as the set of equations in force: `Memos::begin_equations` clears the local tables where an equation is assumed, where it is retracted, and around a settlement. The open term is reduced before the arm, inside it, and after it; the first and third are the stuck successor and the second is `1`, and the uncached certifier agrees on all three.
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

    let mut uncached = Certifier::uncached(1_000_000);
    assert_eq!(
        sequence(&mut uncached),
        [before, inside, after],
        "the memos changed no reduct on any side of the arm"
    );
}

/// A quotient whose only local is the proof of its bound names a local, and its reduct lives as such a term's does: an equation answers it inside its arm alone. A fold reads no proof, so `6 / 2` under the proof `p` folds to `3` as it does under any proof, and only the free-variable walk, which hands the proof of a bound out beside the operands (`Intrinsic::for_each_operand`), says the term is not local-free. Counted local-free, it would take the closed machine, file its reduct in the tables that live the declaration and record no equation, so the arm's `0` would never be its answer.
///
/// The quotient is reduced before the arm, inside it and after it, as `a_remembered_reduct_does_not_outlive_the_equations_it_was_taken_under` reduces its open term, and the uncached certifier agrees on all three.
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

    let mut uncached = Certifier::uncached(1_000_000);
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
#[test]
fn a_case_equation_answers_a_term_the_budget_cannot_reduce() {
    let budget = Cost::FRAME.get() * 4;
    let key = fill!("#NatAdd(${chain}, n),", chain = added("0", 100_000));

    let mut control = Certifier::new(budget);
    let [unaffordable] = under(&mut control, "n: #NatType", &key);
    assert!(
        control
            .reduce(unaffordable)
            .is_err_and(|spent| spent.is_exhausted()),
        "the fold has to be unaffordable, or the subject's answer proves nothing"
    );

    let mut subject = Certifier::new(budget);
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
const KONST: &str = "def /konst: (x: #NatType) -> #NatType = (x: #NatType) => 7;";

/// A term that names neither a local nor a loop is never refined, however an equation's reduced spelling settles.
///
/// **The interlock's other half, and the one the written key does not cover.** `Scope::refine` admits only a scrutinee that names one of the two, so nothing an equation is *recorded* under can collide with what the evaluation memos store; a reduced spelling is whatever reduction returned, and can perfectly well name neither. What holds the line there is `refined_reduct`'s gate: a term that is not the scope's is not probed at all, so it cannot be answered by an equation and its remembered reduct cannot outlive the arm.
///
/// Both sides are asserted for the reason `a_case_equation_reaches_the_reduct_and_not_the_memos` asserts both: the inside reduct is what a leak would corrupt, and the outside one is what a leaked memo entry would then hand back.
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
/// The memo's declaration-lived tables hold only the declaration's terms, and no equation is recorded under a spelling that names neither a local nor a loop (`records_case_equation`), so an entry can never stand in for an answer an equation in force would give. The fixture asks for exactly that: `konst(1)` reduced outside, then an arm that would equate `konst(1)` with `0` were the equation recorded, and the same term asked inside it — of a caching certifier and an uncaching one, which must agree.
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
    let mut uncached = Certifier::uncached(1_000_000);

    assert_eq!(cached, [Ok(term("7")), Ok(term("7"))]);
    assert_eq!(
        sequence(&mut uncached),
        cached,
        "the memo changed an answer inside the arm"
    );
}

/// `/circles`, a function of one number declared as a recursion not shown to end.
fn declare_circles(certifier: &mut Certifier) {
    let circles = Global::Authored(Authored::from(["circles"]));
    certifier
        .declare(
            &circles,
            &term("(x: #NatType) -> #NatType"),
            &UniverseContext::default(),
        )
        .expect("a name is declared once");
    certifier.file_totality(&circles, Totality::Unfounded);
}

/// A call of a loop, a recursion not shown to end, is the scope's inside an arm on one and the declaration's outside: remembered before the arm, it is asked anew within, and what the arm answers is not what it comes to after.
///
/// The certifier with no memo says the same, so what was asked first decides nothing; and `/konst(1)`, which names no loop, is `7` throughout.
#[test]
fn a_call_of_a_loop_remembered_before_an_arm_on_one_is_asked_anew_inside_it() {
    let sequence = |certifier: &mut Certifier| {
        declared(certifier, KONST);
        declare_circles(certifier);
        let [called, over, computed] =
            ["/circles(1)", "/konst(/circles(1))", "/konst(1)"].map(term);
        let read = |certifier: &mut Certifier| {
            [&called, &over, &computed].map(|term| certifier.reduce_forced(term.clone()))
        };

        let before = read(certifier);
        let inside = certifier.scoped(|certifier| {
            certifier
                .refine(called.clone(), term("0"))
                .expect("an equation about a loop is recorded");
            read(certifier)
        });

        [before, inside, read(certifier)]
    };

    let cached = sequence(&mut certifier());
    let outside = ["/circles(1)", "7", "7"].map(|text| Ok(term(text)));
    let inside = ["0", "7", "7"].map(|text| Ok(term(text)));

    assert_eq!(cached, [outside.clone(), inside, outside]);
    assert_eq!(
        sequence(&mut Certifier::uncached(1_000_000)),
        cached,
        "what was remembered changed an answer"
    );
}

/// An equation is settled again under an arm on an expression, with the arm's equation in view. The guard `match e(c) | false => k(1) | true => k(0) end`, settled where it is recorded, is the match stuck on `e(c)`; in an arm on `e(c)` at `true` it is `k(0)`, so the guard answers `k(0)` there, and `k(1)` in the arm at `false`.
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

/// A value is answered only by a case that names neither a local nor a loop. Each guard is a match on `e(c)`, so an arm on `e(c)` at `true` spells it as its `true` arm: a pair assumed the pair turned round, a number past a floor assumed another, one assumed a call of a loop past the floor, and three assumed `5`, `0` though it stands past it, and `(0, 1)`. A form that comes to one of the first three is that value still, and one that comes to any of the others is the case. The written spellings are asked all the same: a guard spelled `f(c)`, which is a scrutinee itself, assumed `(d, c)`, is that pair.
#[test]
fn a_value_is_answered_only_by_a_case_that_names_nothing() {
    let mut certifier = Certifier::new(20_000);
    declare_circles(&mut certifier);
    let rows = [
        ("{#NatType, #NatType}", "(c, d)", "(d, c)", "(c, d)"),
        (
            "#NatType",
            "#Nat(Succ(1, c))",
            "#Nat(Succ(1, d))",
            "#Nat(Succ(1, c))",
        ),
        (
            "#NatType",
            "#Nat(Succ(2, c))",
            "#Nat(Succ(2, /circles(1)))",
            "#Nat(Succ(2, c))",
        ),
        ("#NatType", "#Nat(Succ(3, c))", "5", "5"),
        ("#NatType", "#Nat(Succ(6, c))", "0", "0"),
        ("{#NatType, #NatType}", "(d, d)", "(0, 1)", "(0, 1)"),
        ("{#NatType, #NatType}", "f(c)", "(3, 3)", "(d, c)"),
    ];
    // Each guard, a form that comes to what it is spelled, its case, and what the form comes to.
    let written = rows.map(|(goal, spelled, case, comes_to)| {
        let [guard, form] = ["8", "9"].map(|closed| {
            let closed = match goal {
                "#NatType" => closed.to_string(),
                _ => format!("({closed}, {closed})"),
            };
            fill!(
                "#{goal = ${goal}} match e(c) | false => ${closed} | true => ${spelled} end",
                goal,
                closed,
                spelled
            )
        });

        [&guard, &form, case, comes_to].join(", ")
    });
    let terms = under::<31>(
        &mut certifier,
        "c: #NatType, d: #NatType, e: (x: #NatType) -> #BoolType, \
         f: (x: #NatType) -> {#NatType, #NatType}",
        &["e(c), (d, c), f(c)", &written.join(", ")].join(", "),
    );
    let [key, turned, called, rows @ ..] = terms;
    let (rows, []) = rows.as_chunks::<4>() else {
        unreachable!("each row is four terms")
    };

    certifier.scoped(|certifier| {
        for (scrutinee, case) in [(called, turned), (key, term("true"))] {
            certifier
                .refine(scrutinee, case)
                .expect("the equation records");
        }
        for [guard, _, case, _] in rows {
            certifier
                .refine(guard.clone(), case.clone())
                .expect("the equation records");
        }
        for [_, form, _, comes_to] in rows {
            assert_eq!(certifier.reduce(form.clone()), Ok(comes_to.clone()));
        }
    });
}

/// An answer a reduced spelling gave is final. `/over(f(c))` computes to `f(c)` and is assumed `g(c)`, and `/under(g(c))` computes to `g(c)` and is assumed `f(c)`: each of the two is the other, answered once. The written spellings are still asked of what an answer is: `f(d)`, what `/over(f(d))` computes to, is assumed `g(d)`, itself a scrutinee assumed `7`, so it is `7`.
#[test]
fn an_answer_a_reduced_spelling_gave_is_put_to_none_again() {
    let mut certifier = Certifier::new(20_000);
    declared(
        &mut certifier,
        "def /over: (x: #NatType) -> #NatType = (x: #NatType) => x;\n\n\
         def /under: (x: #NatType) -> #NatType = (x: #NatType) => x;",
    );
    let [f, g, over, back, chained, onward, stuck] = under(
        &mut certifier,
        "c: #NatType, d: #NatType, f: (x: #NatType) -> #NatType, g: (x: #NatType) -> #NatType",
        "f(c), g(c), /over(f(c)), /under(g(c)), f(d), /over(f(d)), g(d)",
    );

    certifier.scoped(|certifier| {
        for (scrutinee, case) in [
            (over, g.clone()),
            (back, f.clone()),
            (onward, stuck.clone()),
            (stuck, term("7")),
        ] {
            certifier
                .refine(scrutinee, case)
                .expect("the equation records");
        }
        for (form, comes_to) in [(f.clone(), g.clone()), (g, f), (chained, term("7"))] {
            assert_eq!(certifier.reduce(form), Ok(comes_to));
        }
    });
}

/// What a value is read as in an arm stays in the arm: `#Nat(Succ(1, n))` is `5` where a call that computes to it is assumed `5`, and itself before the arm and after it, for a local and for a call of a loop. The certifier with no memo says the same.
#[test]
fn what_a_value_is_read_as_in_an_arm_stays_in_the_arm() {
    for argument in ["n", "/circles(1)"] {
        let sequence = |certifier: &mut Certifier| {
            declared(
                certifier,
                "def /next: (n: #NatType) -> #NatType = (n: #NatType) => #Nat(Succ(1, n));\n\n\
                 def /after: (n: #NatType) -> #NatType = (n: #NatType) => #Nat(Succ(1, n));",
            );
            declare_circles(certifier);
            let [call, after, value] = under(
                certifier,
                "n: #NatType",
                &fill!(
                    "/next(${argument}), /after(${argument}), #Nat(Succ(1, ${argument}))",
                    argument
                ),
            );
            let read = |certifier: &mut Certifier| {
                [&after, &value].map(|term| certifier.reduce_forced(term.clone()))
            };

            let before = read(certifier);
            let inside = certifier.scoped(|certifier| {
                certifier
                    .refine(call.clone(), term("5"))
                    .expect("the equation records");
                read(certifier)
            });

            ([before, inside, read(certifier)], value)
        };

        let (cached, value) = sequence(&mut certifier());
        let outside = [Ok(value.clone()), Ok(value)];
        let inside = [Ok(term("5")), Ok(term("5"))];

        assert_eq!(cached, [outside.clone(), inside, outside], "{argument}");
        assert_eq!(
            sequence(&mut Certifier::uncached(1_000_000)).0,
            cached,
            "what was remembered changed an answer for {argument}"
        );
    }
}

/// A spelling settled again under an arm goes with the arm. The guard above is `k(0)` in the arm on `e(c)` at `true`; in the arm beside it, at `false`, which stands at the same position among the equations, it is `k(1)`, and `k(0)` is no term the guard answers.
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

/// A spelling is settled again where the equation a height adds is the first in view that speaks of a loop, since a term naming one was put to no equation a height down. The guard `match /circles(1) | 0 => k(0) | _ + 1 => k(1) end` is spelled again past an equation on `u(b)`, where the call is the declaration's; one height up an arm says the call is `0`, of the call itself or of `/same` of it, and the guard is `k(0)` there.
#[test]
fn a_spelling_is_settled_again_where_a_height_brings_in_the_first_equation_of_a_loop() {
    for (scrutinee, asked_outside) in [
        ("/circles(1)", false),
        ("/circles(1)", true),
        ("/same(/circles(1))", false),
        ("/same(/circles(1))", true),
    ] {
        let mut certifier = certifier();
        declared(
            &mut certifier,
            "def /same: (x: #NatType) -> #NatType = (x: #NatType) => x;",
        );
        declare_circles(&mut certifier);
        let [guard, unrelated, at_nought] = under(
            &mut certifier,
            "b: #NatType, k: (x: #NatType) -> #BoolType, u: (x: #NatType) -> #BoolType",
            "#{goal = #BoolType} match /circles(1) | 0 => k(0) | p + 1 => k(1) end, u(b), k(0)",
        );

        certifier.scoped(|certifier| {
            for equation in [guard, unrelated] {
                certifier
                    .refine(equation, term("true"))
                    .expect("the equation records");
            }
            if asked_outside {
                assert_eq!(
                    certifier.reduce(at_nought.clone()).expect("reduces"),
                    at_nought,
                    "the guard is the stuck match past an equation on `u(b)`"
                );
            }
            certifier.scoped(|certifier| {
                certifier
                    .refine(term(scrutinee), term("0"))
                    .expect("the arm's equation records");
                assert_eq!(
                    certifier.reduce(at_nought).expect("reduces").as_bool(),
                    Some(true),
                    "{scrutinee}, asked outside: {asked_outside}"
                );
            });
        });
    }
}

/// A spelling is settled again where a spelling it reads has moved, though the equation a height adds answers none of its forms. The guard `match k(0) | false => s(2) | true => s(1) end` reads the guard `match e(c) | false => k(1) | true => k(0) end` at its scrutinee, one height down; an arm on `e(c)` moves that one to `k(0)` where it is read a height past the arm, so there the first takes its `true` arm, `s(1)`, and answers `s(1)`.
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

/// A reduct that *drops* a local is still reached, which is the direction `curios_rules::could_answer` must not be strict in.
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
        "def /second: (x: #NatType, y: #NatType) -> #NatType = (x: #NatType, y: #NatType) => y;",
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

/// `g`, a name with a type and no body, declared in `certifier` and filed as shown to end: no text writes a definition without one, so the entry is declared as a judgment declares one before its body.
fn declare_g(certifier: &mut Certifier) {
    let g = Global::Authored(Authored::from(["g"]));
    certifier
        .declare(
            &g,
            &term("(x: #NatType) -> #NatType"),
            &UniverseContext::default(),
        )
        .expect("a name is declared once");
    certifier.file_totality(&g, Totality::Total);
}

/// A restated equation is recorded by the rule every equation is: one the solution leaves naming neither a local nor a loop is not.
///
/// `g` is shown to end, so `g(n) < 5` at `n := 0` names neither, and an equation about such a term would leave the evaluation memos an entry resting on an equation the arm's exit retracts (`curios_rules::records_case_equation`). The instance therefore stays the stuck term it is.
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
            certifier.bind(&n, &term("#NatType"), &term("0"));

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

/// A reduct taken under an arm's binding does not outlive the types the binding re-assumed its locals at. Binding `b` to `true`, as the arm of a `match b` at `true` does, records no equation and re-assumes `f : (z: D(b)) -> Nat` and `p`, `q : D(b)` at `D(true)`, where `D(b)` is `match b | false => Nat | true => {}`: there `{}` has one inhabitant, `f(p)` and `f(q)` are one term, and a match on a proof of `Same(f(p), f(q))` is its one arm at `f(p)`. Before the binding and after it the type is stuck and the match stands, with the memos on as with them off.
#[test]
fn a_remembered_reduct_does_not_outlive_the_types_a_binding_re_assumed_its_locals_at() {
    let sequence = |mut certifier: Certifier| {
        declared(
            &mut certifier,
            "induct /Same: (x: #NatType, y: #NatType) -> pub Prop\n| same(z: #NatType): (z, z)\nend",
        );
        let same = "#{node = InductType} /Same()(f(p), f(q))";
        let (locals, [matched, taken]) = hypotheses(
            &mut certifier,
            &fill!(
                "b: #BoolType, f: (z: ${shaped}) -> #NatType, p: ${shaped}, q: ${shaped}, e: ${same}",
                shaped = "#{goal = Type} match b | false => #NatType | true => {} end",
                same
            ),
            &fill!(
                "#{goal = #NatType, cases = {family = /Same, stated = ${same}}} match e | same(z) => z end, f(p),",
                same
            ),
        );
        let fires = |certifier: &mut Certifier| {
            certifier
                .reduce_forced(matched.clone())
                .map(|reduct| reduct == taken)
        };

        let before = fires(&mut certifier);
        let inside = certifier.scoped(|certifier| {
            certifier.bind(&locals[0], &term("#BoolType"), &term("true"));
            fires(certifier)
        });
        let after = fires(&mut certifier);

        [before, inside, after]
    };

    let cached = sequence(certifier());

    assert_eq!(cached, [Ok(false), Ok(true), Ok(false)]);
    assert_eq!(cached, sequence(Certifier::uncached(1_000_000)));
}

/// What an equation's reduced spelling answers with is asked about as written where reduction stops at it, though it is put to no reduced spelling again. `NatLe(n + (30 + 34), b)` is assumed `NatLe((0 + a) + 1, b)`, which is no key and folds to the key `NatLe(Succ(1, a), b)`, assumed `true`, only where reduction stops. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
#[test]
fn what_a_reduced_spelling_answers_is_asked_about_as_written_where_it_stops() {
    let binders = "n: #NatType, a: #NatType, b: #NatType";
    let folding = "#NatLe(#NatAdd(n, #NatAdd(30, 34)), b),";
    let mut control = certifier();
    let [written] = under(&mut control, binders, folding);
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
            folding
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
#[test]
fn a_projections_equation_follows_the_solution_an_arm_is_checked_under() {
    let mut certifier = certifier();
    let (locals, [written, at_zero]) = hypotheses(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> {#NatType, #NatType}",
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

/// An equation an arm restated answers nothing for as long as the arm stands, whatever bracket the arm opens and closes and however early: under `f(n)` assumed `3`, an arm that solves `n` to `0` holds `f(0)` alone, past a bracket closed before the arm has bound its solution, as typing a solution that is a function opens one. The recorded equation answers again once the arm closes.
#[test]
fn an_equation_an_arm_restated_answers_nothing_past_a_bracket_closed_before_the_solution_is_bound()
{
    let mut certifier = certifier();
    let (locals, [written, at_zero]) = hypotheses(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> #NatType",
        "f(n), f(0)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(written.clone(), term("3"))
            .expect("the equation records");
        certifier.scoped(|certifier| {
            certifier.restate_refinements(&[(locals[0], term("0"))]);
            certifier.scoped(|_| ());

            assert_eq!(certifier.refinement_of(&at_zero), Some(term("3")));
            assert_eq!(certifier.refinement_of(&written), None);
        });

        assert_eq!(certifier.refinement_of(&written), Some(term("3")));
        assert_eq!(certifier.refinement_of(&at_zero), None);
    });
}

/// An equation on a projection answers a projection of another spelling of its base, which conversion holds one with it. The elaborator's `reduce::refinement_tests` holds this proposition under this name.
#[test]
fn a_projections_equation_answers_another_spelling_of_its_base() {
    let mut certifier = certifier();
    let [written, respelled] = under(
        &mut certifier,
        "n: #NatType, f: (x: #NatType) -> {#NatType, #NatType}",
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
#[test]
fn an_equations_filter_reads_with_no_projections_equation_in_force() {
    let mut certifier = certifier();
    let [projection, call, form] = under(
        &mut certifier,
        "n: #NatType, b: #NatType, c: #NatType, p: (x: #NatType) -> {#NatType, #NatType}, f: (x: #NatType) -> #NatType",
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
#[test]
fn a_projections_equation_answers_a_term_the_budget_cannot_reduce() {
    let budget = Cost::FRAME.get() * 4;
    let projection = fill!("(#NatAdd(${chain}, n)).0,", chain = added("0", 100_000));

    let mut control = Certifier::new(budget);
    let [unaffordable] = under(&mut control, "n: #NatType", &projection);
    assert!(
        control
            .reduce(unaffordable)
            .is_err_and(|spent| spent.is_exhausted()),
        "the base has to be unaffordable, or the subject's answer proves nothing"
    );

    let mut subject = Certifier::new(budget);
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

/// An arm that solves a variable restates an equation that names nothing of it: under `f(m)` assumed `3`, an arm that solves `n` holds an instance of its own in the recorded one's place, and the recorded one again once it closes.
#[test]
fn an_arm_that_solves_a_variable_restates_an_equation_that_names_nothing_of_it() {
    let mut certifier = certifier();
    let (locals, [apart]) = hypotheses(
        &mut certifier,
        "n: #NatType, m: #NatType, f: (x: #NatType) -> #NatType",
        "f(m),",
    );
    let positions = |certifier: &Certifier| {
        let assumed = certifier.scope.assumed();
        assumed.into_iter().map(|(at, _)| at).collect::<Vec<_>>()
    };

    certifier.scoped(|certifier| {
        certifier
            .refine(apart.clone(), term("3"))
            .expect("the equation records");
        certifier.scoped(|certifier| {
            assert!(
                certifier
                    .restate_refinements(&[(locals[0], term("0"))])
                    .is_empty(),
                "the solution changed none"
            );
            assert_eq!(positions(certifier), vec![None, Some(0)]);
            assert_eq!(certifier.refinement_of(&apart), Some(term("3")));
        });
        assert_eq!(positions(certifier), vec![Some(0)]);
    });
}

/// A local is bound again by the arm that solves it, which has restated every equation in view by then. Bound again under one no arm restated, which may have settled to what reads it, it is this checker's mistake.
#[test]
#[should_panic(expected = "a local opened again under an equation no arm restated")]
fn a_local_is_not_bound_again_under_an_equation_no_arm_restated() {
    let mut certifier = certifier();
    let (locals, [apart]) = hypotheses(
        &mut certifier,
        "m: #NatType, f: (x: #NatType) -> #NatType",
        "f(m),",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(apart, term("3"))
            .expect("the equation records");
        certifier.assume(&locals[0], &term("#BoolType"));
    });
}
/// A guard answers what it is spelled as under an arm inside it, a binder that arm brings in among it: under `f(n) <= 9`, an arm that takes `f(n)` for `k + 1` spells the guard `k + 1 <= 9`, which names `k` where the guard as written names `n`. It is answered whichever form was asked first: a form over `n` alone settles the guard there ahead of it. The control is a bound the guard does not state.
#[test]
fn a_guard_answers_a_form_over_a_binder_an_arm_inside_it_brings_in() {
    for asked_before in [false, true] {
        let mut certifier = certifier();
        let [guard, call, case, over_n, stated, past] = under(
            &mut certifier,
            "f: (x: #NatType) -> #NatType, n: #NatType, k: #NatType",
            "#NatLe(f(n), 9), f(n), #NatAdd(k, 1), #NatLe(n, 3), \
             #NatLe(#NatAdd(k, 1), 9), #NatLe(#NatAdd(k, 1), 8)",
        );

        certifier.scoped(|certifier| {
            certifier
                .refine(guard, term("true"))
                .expect("the guard records");
            certifier
                .refine(call, case)
                .expect("the arm's equation records");
            if asked_before {
                assert_eq!(certifier.reduce(over_n).expect("reduces").as_bool(), None);
            }

            assert_eq!(
                certifier.reduce(stated).expect("reduces").as_bool(),
                Some(true),
                "asked before: {asked_before}"
            );
            assert_eq!(certifier.reduce(past).expect("reduces").as_bool(), None);
        });
    }
}

/// Beside an equation no arm could record of its scrutinee a guard answers what it is written as, and no form over a binder an arm inside it brings in. Under `f(n) <= 9` and `f(n)` at `k + 1`, `k + 1 <= 9` is the guard; where `h(n)` stands for `g(n)`, a term read on, for `n + 1`, which names a binder of its own key, or for `k + 2`, which names one the arm brought in, it is put to no guard over `n`. It is told by where the form stands and not by what was asked before: answered outside the arm that records such an equation, whether or not it is asked there, unanswered in that arm and in an arm inside it, and answered again once the arm is left.
#[test]
fn a_guard_answers_no_form_over_a_brought_binder_beside_an_equation_no_arm_could_record() {
    for (value, asked_outside) in ["g(n)", "#NatAdd(n, 1)", "#NatAdd(k, 2)"]
        .into_iter()
        .flat_map(|value| [(value, false), (value, true)])
    {
        let mut certifier = certifier();
        let [guard, call, case, stated, other, read_on, inner, inner_case] = under(
            &mut certifier,
            "f: (x: #NatType) -> #NatType, g: (x: #NatType) -> #NatType, \
             h: (x: #NatType) -> #NatType, n: #NatType, k: #NatType, j: #NatType",
            &fill!(
                "#NatLe(f(n), 9), f(n), #NatAdd(k, 1), #NatLe(#NatAdd(k, 1), 9), h(n), ${value}, \
                 g(k), #NatAdd(j, 1)",
                value
            ),
        );
        let answered = |certifier: &mut Certifier| {
            certifier.reduce(stated.clone()).expect("reduces").as_bool()
        };
        let at = format!("`h(n)` for `{value}`, asked outside: {asked_outside}");

        certifier.scoped(|certifier| {
            certifier
                .refine(guard, term("true"))
                .expect("the guard records");
            certifier
                .refine(call, case)
                .expect("the arm's equation records");
            if asked_outside {
                assert_eq!(answered(certifier), Some(true), "{at}");
            }
            certifier.scoped(|certifier| {
                certifier
                    .refine(other, read_on)
                    .expect("the equation records");
                assert_eq!(answered(certifier), None, "{at}");
                certifier.scoped(|certifier| {
                    certifier
                        .refine(inner, inner_case)
                        .expect("the inner arm's equation records");
                    assert_eq!(answered(certifier), None, "{at}");
                });
            });
            assert_eq!(answered(certifier), Some(true), "{at}");
        });
    }
}

/// What a guard answers is told from the form, and not from what was asked before it: `x * x <= 2` is `z + 1 <= 2` where an arm on a term that comes to `x * x` takes it for `z + 1`, and a form over `z` is answered alike whether nothing was asked ahead of it, one over `x`, or one over `y`, which settles that arm's equation, and then one over `x`, which settles the guard past it.
#[test]
fn what_a_guard_answers_is_not_told_by_what_was_asked_before() {
    let [unasked, past_one, past_two] = [0, 1, 2].map(|asked| {
        let mut certifier = certifier();
        let [call, case, guard, inner, inner_case, over_y, over_x, stated] = under(
            &mut certifier,
            "g: (y: #NatType) -> #NatType, y: #NatType, x: #NatType, z: #NatType",
            "g(y), #NatAdd(x, 1), #NatLe(#NatMul(x, x), 2), \
             #NatMul(#NatSub(g(y), 1), #NatSub(g(y), 1)), #NatAdd(z, 1), \
             #NatLe(y, 49), #NatLe(x, 49), #NatLe(#NatAdd(z, 1), 2)",
        );

        certifier.scoped(|certifier| {
            for (scrutinee, value) in [(call, case), (guard, term("true")), (inner, inner_case)] {
                certifier
                    .refine(scrutinee, value)
                    .expect("the equation records");
            }
            for form in [over_y, over_x].into_iter().skip(2 - asked) {
                certifier.reduce(form).expect("reduces");
            }

            certifier.reduce(stated).expect("reduces").as_bool()
        })
    });

    assert_eq!(unasked, past_one);
    assert_eq!(unasked, past_two);
}

/// A spelling is settled again where the equation a height adds answers a form over a binder another arm brings in, which no name of its key tells: under `f(n)` at `k + 1`, a guard stuck on `k + 1 <= 9` is `p(0)` in an arm on `f(n) <= 9`.
#[test]
fn a_spelling_is_settled_again_where_the_equation_added_answers_through_a_binder_brought_in() {
    let mut certifier = certifier();
    let [call, case, guard, unrelated, key, at_true] = under(
        &mut certifier,
        "f: (x: #NatType) -> #NatType, p: (x: #NatType) -> #BoolType, u: (x: #NatType) -> #BoolType, n: #NatType, k: #NatType",
        "f(n), #NatAdd(k, 1), #{goal = #BoolType} match #NatLe(#NatAdd(k, 1), 9) | false => p(1) | true => p(0) end, u(n), #NatLe(f(n), 9), p(0)",
    );

    certifier.scoped(|certifier| {
        certifier
            .refine(call, case)
            .expect("the arm that brings `k` in records");
        certifier
            .refine(guard, term("true"))
            .expect("the guard records");
        certifier
            .refine(unrelated, term("true"))
            .expect("the unrelated equation records");
        assert_eq!(
            certifier.reduce(at_true.clone()).expect("reduces"),
            at_true,
            "the guard is the stuck match past an equation on `u(n)`"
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
}
