//! What the certifier's reduction asks of its conversion: the guards and questions it answers through the shared analysis, asking nothing itself, and the reducts and verdicts it remembers by the reduction that reached them.

use {
    super::test_support::*,
    crate::{test_support::*, *},
    curios_analysis::{Driver, test_support::*},
    curios_common::fill,
    curios_core::{Reducer, Term},
};

/// Assume `guard` holds, for the arm `inside` runs in.
fn guarded<T>(
    certifier: &mut Certifier,
    guard: &Term,
    inside: impl FnOnce(&mut Certifier) -> T,
) -> T {
    certifier.scoped(|certifier| {
        certifier
            .refine(guard.clone(), term("true"))
            .expect("the equation records");
        inside(certifier)
    })
}

/// A guard answers a term the carriers' readers hold equal to it: its sum commuted, and its dual with the sum commuted, neither a spelling the key is held under.
///
/// Conversion holds `a + b < 10` and `b + a < 10` equal wherever no arm stands, by the comparisons' linear views. Inside the guard's arm the written spelling is `true` by its equation, so while nothing answered the respelling, conversion refused inside the arm a pair it held outside it. `curios_analysis::answers` is the rule, the elaborator's reducer asks it at the same point, and `curios-elab`'s `reduce::question_tests` holds this proposition under this name.
///
/// Mutation-checked: with `answers` holding only a term identical to its key, both respellings stay stuck.
#[test]
fn a_guard_answers_a_term_the_readers_hold_equal_to_it() {
    let mut certifier = certifier();
    let [guard, commuted, dual] = under(
        &mut certifier,
        "a: #NatType, b: #NatType",
        "#NatLe(#NatAdd(#NatAdd(a, b), 1), 10), #NatLe(#NatAdd(#NatAdd(b, a), 1), 10), #NatLe(10, #NatAdd(b, a))",
    );

    guarded(&mut certifier, &guard, |certifier| {
        assert_eq!(
            certifier
                .reduce(commuted.clone())
                .expect("reduces")
                .as_bool(),
            Some(true)
        );
        assert_eq!(
            certifier.reduce(dual).expect("reduces").as_bool(),
            Some(false)
        );
    });

    assert_eq!(
        certifier.reduce(commuted).expect("reduces").as_bool(),
        None,
        "outside the arm the respelling is the stuck comparison it is"
    );
}

/// The hypotheses the tests of what reduction asks conversion share: `a`, `b`, `c` at `Nat`, `f: (Nat) -> Nat` and `h: (Bool) -> Nat`.
const ASKED: &str = "a: #NatType, b: #NatType, c: #NatType, f: (x: #NatType) -> #NatType, h: (flag: #BoolType) -> #NatType, u: (g: (x: #NatType) -> #NatType) -> #NatType";

/// `f(a + b) < 10`, the guard.
const GUARD: &str = "#NatLe(#NatAdd(f(#NatAdd(a, b)), 1), 10)";

/// `f(b + a) < 10`, which conversion holds equal to [`GUARD`] and no reader of the carriers' algebra does: its one atom is another term.
const RESPELLED: &str = "#NatLe(#NatAdd(f(#NatAdd(b, a)), 1), 10)";

/// [`GUARD`], [`RESPELLED`] and then `terms`, each written over [`ASKED`]'s hypotheses opened in `certifier`.
fn asked<const N: usize>(certifier: &mut Certifier, terms: &str) -> [Term; N] {
    under(
        certifier,
        ASKED,
        &fill!(
            "${guard}, ${respelled}, ${terms}",
            guard = GUARD,
            respelled = RESPELLED,
            terms
        ),
    )
}

/// A guard answers a term the certifier's own conversion holds equal to its scrutinee: a call respelled in its argument, the guard's dual over that call, and — where the scrutinee is no operation of the algebra — the call itself. The control is a call on another argument.
///
/// The shared rule hands the question back and the certifier asks its conversion; `curios-elab`'s `reduce::question_tests` holds this proposition under this name. Mutation-checked: asked of the whole pair with the key's own equation left in force, the key reduces to its case value and the call is never the scrutinee.
#[test]
fn a_guard_answers_a_term_conversion_holds_equal_to_it() {
    let mut certifier = certifier();
    let [guard, respelled, dual, other, key, call, other_call] = asked(
        &mut certifier,
        "#NatLe(10, f(#NatAdd(b, a))), #NatLe(#NatAdd(f(#NatAdd(a, c)), 1), 10), f(#NatAdd(a, b)), f(#NatAdd(b, a)), f(#NatAdd(a, c))",
    );

    guarded(&mut certifier, &guard, |certifier| {
        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true)
        );
        assert_eq!(
            certifier.reduce(dual).expect("reduces").as_bool(),
            Some(false)
        );
        assert_eq!(certifier.reduce(other).expect("reduces").as_bool(), None);
    });

    certifier.scoped(|certifier| {
        certifier
            .refine(key, term("0"))
            .expect("the equation records");

        assert_eq!(certifier.reduce(call), Ok(term("0")));
        assert_eq!(certifier.reduce(other_call.clone()), Ok(other_call));
    });
}

/// A shared analysis reads a term by plain reduction, which asks the certifier's conversion nothing: under a guard, the respelling a judgment's reduction answers by asking stays stuck through `Driver::force`. Totality and positivity read terms this way, and conversion's proof irrelevance is sound because acceptance waits on totality, so what totality reads may rest on no verdict of conversion's.
///
/// Mutation-checked: with `Driver::force` reducing as a judgment does, the respelling is `true` to the analysis.
#[test]
fn a_shared_analysis_reads_a_term_by_reduction_that_asks_nothing() {
    let mut certifier = certifier();
    let [guard, respelled] = asked(&mut certifier, "");

    guarded(&mut certifier, &guard, |certifier| {
        let read = Driver::force(certifier, &respelled).expect("reduces");
        assert_eq!(read.as_bool(), None);
        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true),
            "the judgment's own reduction answers it, or the reading above proves nothing"
        );
    });
}

/// A reduct is remembered by the reduction that took it: what plain reduction made of a term does not answer for it where a judgment reduces it, nor the other way, whichever came first. Both orders are run, each in an arm of its own so neither meets the other's reducts, on a certifier with its memos on and on one with them off, which must agree.
///
/// Mutation-checked both ways at each entry point's table: a hit read from the judgment's table whichever reduction asks hands plain reduction the judgment's `true` in the first order, and a store filed there whichever reduction took it hands the judgment plain reduction's stuck form in the second.
#[test]
fn a_reduct_is_remembered_by_the_reduction_that_took_it() {
    let orders = |certifier: &mut Certifier| {
        let [guard, respelled] = asked(certifier, "");
        // Through the forced entry point on both sides, which reads and writes the forced table and, beneath it, the unforced one.
        let judged = |certifier: &mut Certifier| {
            certifier
                .reduce_forced(respelled.clone())
                .expect("reduces")
                .as_bool()
        };
        let read = |certifier: &mut Certifier| {
            Driver::force(certifier, &respelled)
                .expect("reduces")
                .as_bool()
        };

        let judged_first = guarded(certifier, &guard, |certifier| {
            [judged(certifier), read(certifier)]
        });
        let read_first = guarded(certifier, &guard, |certifier| {
            [read(certifier), judged(certifier)]
        });
        [judged_first, read_first]
    };

    let cached = orders(&mut certifier());
    assert_eq!(cached, [[Some(true), None], [None, Some(true)]]);
    assert_eq!(
        orders(&mut Certifier::uncached(1_000_000, SYNTAX)),
        cached,
        "the memos changed what one reduction or the other makes of the term"
    );
}

/// A question reduction puts to conversion is answered by plain reduction, so an answer that needs a question answered inside a question is refused. Under the guards `f(a + b) < 10` and `h(f(a + b) < 10) < 5`, the term `h(f(b + a) < 10) < 5` is the second guard's scrutinee only to a conversion that asks the first guard about the respelled argument, and it stays stuck. The second guard names every binder the term names, so the filter in front of it passes the term and nothing but the question inside the question stands in the way. That is what ends the regress of reduction asking conversion asking reduction, and it leaves a question one conversion the budget bounds.
///
/// Mutation-checked: with the lookup asking under plain reduction too, the question decides the argument and the term is `true`.
#[test]
fn a_question_is_answered_by_reduction_that_asks_nothing() {
    let mut certifier = certifier();
    let [guard, respelled, over_guard, nested] = asked(
        &mut certifier,
        &fill!(
            "#NatLe(#NatAdd(h(${guard}), 1), 5), #NatLe(#NatAdd(h(${respelled}), 1), 5)",
            guard = GUARD,
            respelled = RESPELLED
        ),
    );

    guarded(&mut certifier, &guard, |certifier| {
        certifier
            .refine(over_guard, term("true"))
            .expect("the equation records");

        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true),
            "one question deep the argument is decided, or the refusal below proves nothing"
        );
        assert_eq!(certifier.reduce(nested).expect("reduces").as_bool(), None);
    });
}

/// The hypotheses the tests of a call under two proofs share: `a` at `Nat`, a proposition `bound`, two proofs of it, and `w: (n: Nat, at: bound) -> Nat`.
const PROVED: &str =
    "a: #NatType, bound: Prop, w: (n: #NatType, at: bound) -> #NatType, p1: bound, p2: bound";

/// A guard answers a call under another proof of its bound, and so does a match on the call itself. `w(a, p2) < 10` is the scrutinee `w(a, p1) < 10` to the certifier's conversion, which reads no proof, and it names a proof the key does not: so it is no reduct of the key. The filter that keeps settlement rare (`curios_analysis::could_answer`) counts the binders a form reads that the key does not, and passes over one that is itself a proof.
///
/// `curios-elab`'s `reduce::question_tests` holds this proposition under this name, and `curios`'s `tests::respelling` puts the programs through both checkers. Mutation-checked: with a proof counted as any other binder, both forms stay stuck.
#[test]
fn a_guard_answers_a_call_under_another_proof_of_its_bound() {
    let mut certifier = certifier();
    let [below_first, below_second, call_first, call_second] = under(
        &mut certifier,
        PROVED,
        "#NatLe(#NatAdd(w(a, p1), 1), 10), #NatLe(#NatAdd(w(a, p2), 1), 10), w(a, p1), w(a, p2)",
    );

    guarded(&mut certifier, &below_first, |certifier| {
        assert_eq!(
            certifier
                .reduce(below_second.clone())
                .expect("reduces")
                .as_bool(),
            Some(true)
        );
    });
    certifier.scoped(|certifier| {
        certifier
            .refine(call_first, term("0"))
            .expect("the equation records");
        assert_eq!(certifier.reduce(call_second), Ok(term("0")));
    });

    assert_eq!(
        certifier.reduce(below_second).expect("reduces").as_bool(),
        None,
        "with no guard the form is the stuck comparison it is"
    );
}

/// A form naming a binder the key does not, where reducing an argument erases it, is answered: `f(b + 0 * c) < 10` converts with the guard `f(b) < 10`, and its argument `b + 0 * c`, reduced, names no `c`, so the filter that keeps settlement rare reads past it as conversion does, and the guard's equation answers the form.
///
/// `curios-elab`'s `reduce::question_tests` holds this proposition under this name. Mutation-checked: with the filter counting every binder a form names, a proof apart, the form stays stuck.
#[test]
fn a_binder_an_arguments_reduction_erases_is_read_past() {
    let mut certifier = certifier();
    let [guard, respelled] = under(
        &mut certifier,
        ASKED,
        "#NatLe(#NatAdd(f(b), 1), 10), #NatLe(#NatAdd(f(#NatAdd(b, #NatMul(0, c))), 1), 10)",
    );

    assert_eq!(
        convert(&mut certifier, &term("#BoolType"), &guard, &respelled),
        Ok(true),
        "the two convert, or the answer below is no reading past the binder"
    );
    guarded(&mut certifier, &guard, |certifier| {
        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true)
        );
    });
}

/// A form naming a binder the key does not beneath a lambda's binder is left to conversion: `u((x) => x + 0 * c) < 10` converts with the guard `u((x) => x) < 10`, comparing the two bodies in step, so the filter in front of an equation passes the body (`curios_analysis::could_answer`) and the guard's equation answers the form.
///
/// `curios-elab`'s `reduce::question_tests` holds this proposition under this name. Mutation-checked: with a part beneath a binder of the form's read as it stands, `c` is counted and the form stays stuck.
#[test]
fn a_binder_beneath_a_lambda_is_left_to_conversion() {
    let mut certifier = certifier();
    let [guard, respelled] = under(
        &mut certifier,
        ASKED,
        "#NatLe(#NatAdd(u((x: #NatType) => x), 1), 10), #NatLe(#NatAdd(u((x: #NatType) => #NatAdd(x, #NatMul(0, c))), 1), 10)",
    );

    assert_eq!(
        convert(&mut certifier, &term("#BoolType"), &guard, &respelled),
        Ok(true),
        "the two convert, or the answer below is no reading past the binder"
    );
    guarded(&mut certifier, &guard, |certifier| {
        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true)
        );
    });
}

/// A lambda's annotation is left to eta, which never reads it: `u2((x: T(c)) => f2(x)) < 5` converts with the guard `u2(f2) < 5` by eta at `f2`'s function type, though its annotation names `c` and the guard does not, so the filter in front of an equation passes the lambda whole and the guard's equation answers the form.
///
/// `curios-elab`'s `reduce::question_tests` holds this proposition under this name. Mutation-checked: with a lambda's annotation reduced and read, `c` is counted and the form stays stuck.
#[test]
fn a_lambdas_annotation_is_left_to_eta() {
    let mut certifier = certifier();
    let [guard, respelled] = under(
        &mut certifier,
        "c: #NatType, T: (n: #NatType) -> Type, f2: (x: T(c)) -> #NatType, u2: (g: (x: T(c)) -> #NatType) -> #NatType",
        "#NatLe(#NatAdd(u2(f2), 1), 5), #NatLe(#NatAdd(u2((x: T(c)) => f2(x)), 1), 5)",
    );

    assert_eq!(
        convert(&mut certifier, &term("#BoolType"), &guard, &respelled),
        Ok(true),
        "the two convert by eta, or the answer below is no reading past the annotation"
    );
    guarded(&mut certifier, &guard, |certifier| {
        assert_eq!(
            certifier.reduce(respelled).expect("reduces").as_bool(),
            Some(true)
        );
    });
}

/// A comparison's verdict is remembered by the reduction it was reached under: under a guard, the respelling a judgment's reduction answers by asking converts with `true` for a judgment and not for plain reduction, whichever compared first. Both orders are run, each in an arm of its own so neither meets the other's verdicts, and the uncached certifier agrees.
///
/// Mutation-checked both ways: a verdict read from the judgment's table whichever reduction asks hands plain reduction the judgment's `true` in the first order, and one filed there whichever reduction reached it hands the judgment plain reduction's `false` in the second.
#[test]
fn a_verdict_is_remembered_by_the_reduction_that_reached_it() {
    let orders = |certifier: &mut Certifier| {
        let [guard, respelled] = asked(certifier, "");
        let (bool_type, truth) = (term("#BoolType"), term("true"));
        let judged = |certifier: &mut Certifier| {
            convert(certifier, &bool_type, &respelled, &truth).expect("compares")
        };
        let read = |certifier: &mut Certifier| {
            certifier.reading(|certifier| {
                certifier
                    .plainly(|certifier| certifier.convert(&bool_type, &respelled, &truth))
                    .expect("compares")
            })
        };

        let judged_first = guarded(certifier, &guard, |certifier| {
            [judged(certifier), read(certifier)]
        });
        let read_first = guarded(certifier, &guard, |certifier| {
            [read(certifier), judged(certifier)]
        });
        [judged_first, read_first]
    };

    let cached = orders(&mut certifier());
    assert_eq!(cached, [[true, false], [false, true]]);
    assert_eq!(
        orders(&mut Certifier::uncached(1_000_000, SYNTAX)),
        cached,
        "the memos changed what one reduction or the other makes of the comparison"
    );
}

/// An equation's reduced spelling is settled by the reduction that asks for it, once for each. Under the guard `f(a + b) < 10`, the inner guard `f(b + a) < 10 && c < 3` reduces to `c < 3` for a judgment, which asks its conversion about the left operand, and stands as written for plain reduction; so `c < 3` is `true` to a judgment and stuck to an analysis, whichever asked first. `curios-elab`'s `reduce::question_tests` holds this proposition under this name.
///
/// Mutation-checked both ways: with the spelling read as a judgment's whichever reduction asks, plain reduction is handed `true` in the first order, and with it filed there whichever reduction settled it, the judgment meets plain reduction's spelling in the second and answers nothing.
#[test]
fn a_reduced_spelling_is_settled_by_the_reduction_that_asks_for_it() {
    let orders = |certifier: &mut Certifier| {
        let [guard, _, probe, inner] = asked(
            certifier,
            &fill!(
                "#NatLe(#NatAdd(c, 1), 3), #BoolAnd(${respelled}, #NatLe(#NatAdd(c, 1), 3))",
                respelled = RESPELLED
            ),
        );
        let judged = |certifier: &mut Certifier| {
            certifier
                .reduce_forced(probe.clone())
                .expect("reduces")
                .as_bool()
        };
        let read = |certifier: &mut Certifier| {
            Driver::force(certifier, &probe).expect("reduces").as_bool()
        };
        let both = |certifier: &mut Certifier,
                    inside: &dyn Fn(&mut Certifier) -> [Option<bool>; 2]| {
            guarded(certifier, &guard, |certifier| {
                certifier
                    .refine(inner.clone(), term("true"))
                    .expect("the equation records");
                inside(certifier)
            })
        };

        [
            both(certifier, &|certifier| [judged(certifier), read(certifier)]),
            both(certifier, &|certifier| [read(certifier), judged(certifier)]),
        ]
    };

    let cached = orders(&mut certifier());
    assert_eq!(cached, [[Some(true), None], [None, Some(true)]]);
    assert_eq!(
        orders(&mut Certifier::uncached(1_000_000, SYNTAX)),
        cached,
        "the memos changed what one reduction or the other makes of the term"
    );
}

/// A stuck fold is taken again over the atoms the certifier's own conversion holds one: an equality, an ordering and a truncated difference over `f(a + b)` and `f(b + a)` are decided, where a fold that pairs atoms by identity left each stuck and conversion was no congruence under it. The control is a call on another argument, and a fold that decides no more is left as plain reduction spells it, with nothing respelled written back.
///
/// Plain reduction takes no fold again, which the reading through `Driver::force` holds after the judgment's own reduct is remembered. `curios-elab`'s `reduce::question_tests` holds this proposition under this name.
#[test]
fn a_stuck_fold_is_taken_again_over_atoms_conversion_holds_one() {
    let mut certifier = certifier();
    let [equal, at_most, difference, other, undecided] = under(
        &mut certifier,
        ASKED,
        &fill!(
            "#NatEql(${left}, ${right}), #NatLe(${left}, ${right}), #NatSub(${left}, ${right}), #NatEql(${left}, f(#NatAdd(a, c))), #NatLe(#NatAdd(${left}, 1), #NatMul(${right}, c))",
            left = "f(#NatAdd(a, b))",
            right = "f(#NatAdd(b, a))"
        ),
    );

    assert_eq!(
        certifier.reduce(equal.clone()).expect("reduces").as_bool(),
        Some(true)
    );
    assert_eq!(
        certifier.reduce(at_most).expect("reduces").as_bool(),
        Some(true)
    );
    assert_eq!(certifier.reduce(difference), Ok(term("0")));

    assert_eq!(certifier.reduce(other).expect("reduces").as_bool(), None);

    assert_eq!(
        Driver::force(&mut certifier, &equal)
            .expect("reduces")
            .as_bool(),
        None,
        "plain reduction takes no fold again"
    );

    let plain = Driver::force(&mut certifier, &undecided).expect("reduces");
    assert_eq!(certifier.reduce(undecided), Ok(plain));
}

/// A fold inside a question is not taken again, a question being answered by plain reduction (`a_question_is_answered_by_reduction_that_asks_nothing` holds the same of a guard's lookup): `h(f(a + b) == f(b + a)) == h(true)` stays stuck, its two calls being one only to a conversion that takes the fold in the first one's argument again.
///
/// Mutation-checked: with the fold taken again under plain reduction too, the question decides the argument and the comparison is `true`.
#[test]
fn a_fold_inside_a_question_is_not_taken_again() {
    let mut certifier = certifier();
    let [equal, nested] = under(
        &mut certifier,
        ASKED,
        &fill!(
            "${equal}, #NatEql(h(${equal}), h(true))",
            equal = "#NatEql(f(#NatAdd(a, b)), f(#NatAdd(b, a)))"
        ),
    );

    assert_eq!(
        certifier.reduce(equal).expect("reduces").as_bool(),
        Some(true),
        "one question deep the fold is decided, or the refusal below proves nothing"
    );
    assert_eq!(certifier.reduce(nested).expect("reduces").as_bool(), None);
}

/// A `Bool` match on `${scrutinee}` at `Nat`: `2` where it is false, `1` where it is true.
const ON_BOOL: &str = "#{goal = #NatType} match ${scrutinee} | false => 2 | true => 1 end";

/// A stuck elimination takes the arm the carriers' algebra reads its scrutinee as, in both reductions: a `Bool` match on `(a < b && c < b) && ¬(a < b)`, a contradiction across connectives no fold sees, is its false arm, and a structural `Nat` match on `(a + b + 1) * (b + a + 1)`, whose distribution has a floor, is its successor arm. Plain reduction takes both, the theory asking no judgment. The controls are a connective the decision diagram leaves open and a product with no floor, whose matches stand. `curios-elab`'s `reduce::question_tests` holds this proposition under this name.
#[test]
fn a_stuck_elimination_takes_the_arm_the_algebra_reads() {
    let mut certifier = certifier();
    let on_bool = |scrutinee: &str| fill!(ON_BOOL, scrutinee);
    let on_product = |floor: usize| {
        fill!(
            "#{goal = #NatType} match #NatMul(#NatAdd(#NatAdd(a, b), ${floor}), #NatAdd(#NatAdd(b, a), ${floor})) | 0 => 10 | pred + 1 => 20 end",
            floor
        )
    };
    let [contradiction, successor, open_connective, open_product] = under(
        &mut certifier,
        ASKED,
        &[
            on_bool("#BoolAnd(#BoolAnd(#NatLe(#NatAdd(a, 1), b), #NatLe(#NatAdd(c, 1), b)), #BoolXor(#NatLe(#NatAdd(a, 1), b), true))"),
            on_product(1),
            on_bool("#BoolAnd(#NatLe(#NatAdd(a, 1), b), #NatLe(#NatAdd(c, 1), b))"),
            on_product(0),
        ]
        .join(", "),
    );

    for decided in [&contradiction, &successor] {
        let arm = certifier.reduce(decided.clone()).expect("reduces");
        assert!(arm.as_nat().is_some(), "{decided:?} stands as {arm:?}");
        assert_eq!(
            Driver::force(&mut certifier, decided),
            Ok(arm),
            "plain reduction takes the arm too"
        );
    }
    assert_eq!(certifier.reduce(contradiction), Ok(term("2")));
    assert_eq!(certifier.reduce(successor), Ok(term("20")));

    for open in [open_connective, open_product] {
        let stuck = certifier.reduce(open.clone()).expect("reduces");
        assert!(stuck.as_nat().is_none(), "{open:?} takes an arm: {stuck:?}");
    }
}

/// A stuck elimination classes its scrutinee's atoms in a judgment's reduction alone: a `Bool` match on `(f(a + b) < c && b < c) && ¬(f(b + a) < c)`, a contradiction once the certifier's conversion holds the two calls one, is its false arm, and plain reduction, which asks nothing, leaves it standing. No fold law reads the two comparisons together, so the classing at the dispatch is what decides it. The control is the same connective over a call on another argument, which no classing makes a contradiction. `curios-elab`'s `reduce::question_tests` holds this proposition under this name.
#[test]
fn a_stuck_elimination_classes_its_scrutinees_atoms_in_a_judgments_reduction_alone() {
    let mut certifier = certifier();
    let on = |other: &str| {
        fill!(
            ON_BOOL,
            scrutinee = fill!(
                "#BoolAnd(#BoolAnd(#NatLe(#NatAdd(f(#NatAdd(a, b)), 1), c), #NatLe(#NatAdd(b, 1), c)), #BoolXor(#NatLe(#NatAdd(${other}, 1), c), true))",
                other
            )
        )
    };
    let [classed, other] = under(
        &mut certifier,
        ASKED,
        &fill!(
            "${classed}, ${other}",
            classed = on("f(#NatAdd(b, a))"),
            other = on("f(#NatAdd(a, c))")
        ),
    );

    assert_eq!(certifier.reduce(classed.clone()), Ok(term("2")));
    let plain = Driver::force(&mut certifier, &classed).expect("reduces");
    assert!(
        plain.as_nat().is_none(),
        "plain reduction classed {classed:?}"
    );

    let other = certifier.reduce(other).expect("reduces");
    assert!(
        other.as_nat().is_none(),
        "a call on another argument classed: {other:?}"
    );
}
