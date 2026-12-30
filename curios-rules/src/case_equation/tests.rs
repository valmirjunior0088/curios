//! The recording rule on each kind of spelling it is asked about, how often the filter reads a form for its keys, and the arm a stuck dispatch takes by what its keys' tests are decided as.

use {
    super::*,
    curios_common::Authored,
    curios_core::{
        Cost, Free, Global, Hearing, Intrinsic, Keyed, Keys, Member, Nat, ReduceError, Reducer,
        Term, Universes,
    },
    curios_num::Binary,
    std::{convert::Infallible, rc::Rc},
};

fn nat(n: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n)))
}

#[test]
fn a_spelling_that_mentions_a_local_carries_an_equation() {
    let n = Free::local(0, Some("n"));

    assert!(records_case_equation(
        &Term::intrinsic(Intrinsic::nat_lt(Term::free_var(&n), nat(2))),
        |_| false
    ));
}

#[test]
fn a_closed_spelling_carries_none() {
    assert!(!records_case_equation(
        &Term::intrinsic(Intrinsic::nat_lt(nat(3), nat(2))),
        |_| false
    ));
}

// A byte's dispatch keyed at `0` and `7` stuck at `h`, its tests decided as each case states them, in key order.
#[test]
fn a_stuck_dispatch_takes_the_arm_its_keys_tests_decide_and_stays_stuck_where_one_is_undecided() {
    let head = Term::free_var(&Free::local(0, Some("h")));
    let keys = Keys::Byte(Keyed::new(vec![(0, nat(10)), (7, nat(17))]).expect("ascending keys"));
    let default = nat(1);
    let tests = catch_all_tests(&head, &keys).collect::<Vec<_>>();
    let taken = |answers: [Option<bool>; 2]| {
        tested_arm(&keys, &default, &head, |test| {
            let position = tests.iter().position(|each| *each == test);
            Ok::<_, Infallible>(answers[position.expect("a test of one of the keys")])
        })
        .expect("no decision fails")
    };

    assert_eq!(taken([Some(false), Some(false)]), Some(nat(1)));
    assert_eq!(taken([None, Some(true)]), Some(nat(17)));
    assert_eq!(taken([Some(false), None]), None);
}

// `p.0` taken for `3`: recorded where nothing says so yet, or where an arm around took it for `4`, and not again.
#[test]
fn an_equation_is_recorded_once() {
    let key = Term::proj(Term::free_var(&Free::local(0, None)), 0);
    let records = |standing: Option<Term>| {
        records_anew(&key, &nat(3), |_| standing.clone(), Term::eq, |_| false)
    };

    assert!(records(None));
    assert!(records(Some(nat(4))));
    assert!(!records(Some(nat(3))));
}

/// A case that holds its scrutinee is recorded where reduction may answer without reading it, in a payload, an argument of a call or beneath a field read, and not where it is always read: beneath a successor, or on a side of a sum, a difference or a quotient.
#[test]
fn an_equation_is_recorded_of_no_case_always_read_through_its_scrutinee() {
    let field = |binder: u64| Term::proj(Term::free_var(&Free::local(binder, None)), 0);
    let (key, other) = (field(0), field(1));
    let above = |term: &Term| Term::intrinsic(Intrinsic::Nat(Nat::Succ(1u32.into(), term.clone())));
    let sum = |left: &Term, right: &Term| {
        Term::intrinsic(Intrinsic::nat_add(left.clone(), right.clone()))
    };
    let records = |case: &Term| records_anew(&key, case, |_| None, Term::eq, |_| false);

    for circle in [
        above(&key),
        sum(&key, &other),
        sum(&nat(1), &sum(&other, &key)),
        Term::intrinsic(Intrinsic::nat_sub(other.clone(), key.clone())),
        Term::intrinsic(Intrinsic::NatDiv {
            dividend: key.clone(),
            divisor: nat(2),
            non_zero: other.clone(),
        }),
    ] {
        assert!(!records(&circle), "{circle:?}");
    }
    for read in [
        above(&other),
        above(&Term::proj(key.clone(), 1)),
        Term::apply(other.clone(), [key.clone()]),
        Term::tuple([nat(1), key.clone()]),
    ] {
        assert!(records(&read), "{read:?}");
    }
}

#[test]
fn a_top_level_name_carries_none() {
    let flag = Global::Authored(Authored::from(["flag"]));

    assert!(!records_case_equation(
        &Term::instance(flag, Universes::default()),
        |_| false
    ));
    assert!(!records_case_equation(
        &Term::proj(Term::instance(flag, Universes::default()), 0),
        |_| false
    ));
}

/// A spelling that names a loop carries an equation though it mentions no local, and a value former carries none whatever it names.
#[test]
fn a_spelling_that_names_a_loop_carries_an_equation() {
    let flag = Global::Authored(Authored::from(["flag"]));
    let named = Term::instance(flag, Universes::default());
    let names_flag = |term: &Term| term.mentions().declarations().any(|name| *name == flag);

    assert!(records_case_equation(&named, names_flag));
    assert!(records_case_equation(
        &Term::proj(named.clone(), 0),
        names_flag
    ));
    assert!(!records_case_equation(
        &Term::tuple(vec![named]),
        names_flag
    ));
}

/// A reducer that reads every part as `reduct` and counts the parts it reads, to which no part is a proof, and which reads no declaration, so that no call builds a value to it.
struct Counting {
    reduct: Term,
    read: usize,
}

impl Reducer for Counting {
    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn reduce(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn reduce_forced(&mut self, _: Term) -> Result<Term, ReduceError> {
        self.read += 1;

        Ok(self.reduct.clone())
    }

    fn unfold_kept(&mut self, term: Term) -> Result<Term, ReduceError> {
        Ok(term)
    }

    fn spend(&mut self, _: Cost) -> Result<(), ReduceError> {
        Ok(())
    }

    fn fresh_binder(&mut self, _: Option<&str>) -> Free {
        unreachable!("the filter opens no binder")
    }

    fn hearing(&self) -> Option<Rc<Hearing>> {
        None
    }

    fn equations_in_force(&self) -> bool {
        false
    }
}

impl ReadsProofs for Counting {
    fn proof_parts(&mut self, _: &Term) -> Result<Vec<usize>, ReduceError> {
        Ok(Vec::new())
    }

    fn built_by_a_call(&self, _: &Term) -> Option<Term> {
        None
    }

    fn names_a_loop(&self, _: &Term) -> bool {
        false
    }
}

/// The equation numbered `number`, keyed on `key` and standing for `value`.
fn assumed<'e>(number: usize, key: &'e Term, value: &'e Term) -> EquationInView<'e> {
    EquationInView {
        equation: [0, number],
        key,
        value,
    }
}

/// A form over a binder an equation brings in is put to each other equation that reaches it, however many stand between: `k`, brought in for a term over `n`, and `j`, for one over `k`, are both within reach of the guard over `n`. Neither is within reach of a guard over `m`, nor of the equation that brings it in.
#[test]
fn a_form_over_a_binder_an_equation_brings_in_is_put_to_the_equations_that_reach_it() {
    let [n, m, k, j] = [0, 1, 2, 3].map(|index| Free::local(index, None));
    let past =
        |name: &Free, by: usize| Term::intrinsic(Intrinsic::nat_add(Term::free_var(name), nat(by)));
    let holds = nat(1);
    let (over_n, over_m, first, second) = (past(&n, 1), past(&m, 1), past(&n, 2), past(&k, 2));
    let (brings_k, brings_j) = (past(&k, 1), past(&j, 1));
    let in_view = [
        assumed(0, &over_n, &holds),
        assumed(1, &over_m, &holds),
        assumed(2, &first, &brings_k),
        assumed(3, &second, &brings_j),
    ];

    for (form, admits) in [(past(&k, 3), vec![0, 3]), (past(&j, 3), vec![0])] {
        let mut reducer = Counting {
            reduct: nat(0),
            read: 0,
        };
        assert_eq!(
            could_answer(&mut reducer, &in_view, &in_view, &[], &form, &[]),
            Ok(admits),
            "{form:?}"
        );
    }
}

/// An equation keyed on a term that names no local, which is on a loop, brings its binders in for every guard: `k + 3` is put to the guard over `m`, and to one on another such term, where it stands for `k + 1`, no name of either guard saying that it does not come to the loop. The equation that brings `k` in is still none of those its form is put to.
#[test]
fn a_binder_the_equation_of_a_loop_brings_in_reaches_every_guard() {
    let [m, k] = [0, 1].map(|index| Free::local(index, None));
    let past =
        |name: &Free, by: usize| Term::intrinsic(Intrinsic::nat_add(Term::free_var(name), nat(by)));
    let [found, other] = ["found", "other"].map(|name| {
        Term::instance(
            Global::Authored(Authored::from([name])),
            Universes::default(),
        )
    });
    let holds = nat(1);
    let (over_m, brings_k) = (past(&m, 1), past(&k, 1));
    let in_view = [
        assumed(0, &over_m, &holds),
        assumed(1, &other, &holds),
        assumed(2, &found, &brings_k),
    ];
    let mut reducer = Counting {
        reduct: nat(0),
        read: 0,
    };

    assert_eq!(
        could_answer(&mut reducer, &in_view, &in_view, &[], &past(&k, 3), &[]),
        Ok(vec![0, 1])
    );
}

/// Beside an equation no arm could record of its scrutinee, in view or withheld, a form is held to the binders each key names. Among the guards and the two arms of the test above stands `m + 2` for a field read: `k + 3` is put to the equation keyed over `k` and to no guard over `n`, and `j + 3`, which no key names, to none.
#[test]
fn beside_an_equation_no_arm_could_record_a_form_is_held_to_the_binders_each_key_names() {
    let [n, m, k, j, w] = [0, 1, 2, 3, 4].map(|index| Free::local(index, None));
    let past =
        |name: &Free, by: usize| Term::intrinsic(Intrinsic::nat_add(Term::free_var(name), nat(by)));
    let holds = nat(1);
    let (over_n, over_m, first, second) = (past(&n, 1), past(&m, 1), past(&n, 2), past(&k, 2));
    let (brings_k, brings_j) = (past(&k, 1), past(&j, 1));
    let (read_on, field) = (past(&m, 2), Term::proj(Term::free_var(&w), 0));
    let arms = [
        assumed(0, &over_n, &holds),
        assumed(1, &over_m, &holds),
        assumed(2, &first, &brings_k),
        assumed(3, &second, &brings_j),
    ];
    let no_arms = [assumed(4, &read_on, &field)];
    let beside = arms.iter().chain(&no_arms).copied().collect::<Vec<_>>();

    for (in_view, withheld) in [(&beside[..], &[][..]), (&arms[..], &no_arms[..])] {
        for (form, admits) in [(past(&k, 3), vec![3]), (past(&j, 3), vec![])] {
            let mut reducer = Counting {
                reduct: nat(0),
                read: 0,
            };
            assert_eq!(
                could_answer(&mut reducer, &arms, in_view, withheld, &form, &[]),
                Ok(admits),
                "{form:?}"
            );
        }
    }
}

/// What an arm records of its own scrutinee is a pattern over binders nothing before it names: a binder, a literal, a successor, a pair, and a list or a run of bytes opened at its front. A call, a sum of two binders, two lists joined, a field read and a pattern that names a binder of its own key are none; nor is a pattern that names a binder an equation recorded before it does, which is the one told whatever order the two are handed in. The type a value carries is read for no binder: a constructed value's parameter and a list's element type may be a binder its key names, as each case of an `Option(A)` names `A`, and the same binder at a field is one the pattern names.
#[test]
fn an_equation_no_arm_could_record_is_told_by_its_value_and_by_what_was_named_before_it() {
    let [n, k, j, t, f] = [0, 1, 2, 3, 4].map(|index| Free::local(index, None));
    let var = Term::free_var;
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let nats = || Term::intrinsic(Intrinsic::NatType);
    let list = |items: Vec<Term>| {
        Term::intrinsic(Intrinsic::List {
            element: nats(),
            items: items.into(),
        })
    };
    let joined = |parts: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(nats(), parts));
    let front = Term::intrinsic(Intrinsic::bytes_append(
        Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
        var(&k),
    ));
    let (key, beside) = (Term::proj(var(&n), 0), Term::proj(var(&n), 1));
    let family = Global::Authored(Authored::from(["Held"]));
    let held = |field: &Free| Term::variant(family, [var(&n)], "held", [var(field)]);
    let opened_over = Term::intrinsic(Intrinsic::list_concat(
        var(&n),
        vec![
            Term::intrinsic(Intrinsic::List {
                element: var(&n),
                items: vec![var(&k)].into(),
            }),
            var(&t),
        ],
    ));
    let reducer = Counting {
        reduct: nat(0),
        read: 0,
    };

    for own in [
        var(&k),
        nat(3),
        sum(var(&k), nat(1)),
        Term::tuple([var(&k), var(&j)]),
        joined(vec![list(vec![var(&k)]), var(&t)]),
        Term::intrinsic(Intrinsic::bytes_concat([front, var(&t)])),
        held(&k),
        opened_over,
    ] {
        assert_eq!(
            first_not_an_arms_own(&reducer, &[assumed(0, &key, &own)]),
            None,
            "{own:?}"
        );
    }
    for other in [
        Term::apply(var(&f), [var(&k)]),
        sum(var(&k), var(&j)),
        joined(vec![var(&k), var(&t)]),
        Term::proj(var(&k), 0),
        sum(var(&n), nat(1)),
        held(&n),
    ] {
        assert_eq!(
            first_not_an_arms_own(&reducer, &[assumed(0, &key, &other)]),
            Some([0, 0]),
            "{other:?}"
        );
    }

    let (opens, names_it) = (sum(var(&k), nat(1)), Term::tuple([var(&k), var(&j)]));
    let (earlier, later) = (assumed(0, &key, &opens), assumed(1, &beside, &names_it));
    assert_eq!(
        first_not_an_arms_own(&reducer, &[earlier, later]),
        Some([0, 1])
    );
    assert_eq!(
        first_not_an_arms_own(&reducer, &[later, earlier]),
        Some([0, 1])
    );
}

/// A form is read once for each set of locals its keys name, and admitted for the keys it would be admitted for one at a time, whichever set is read first. `f(b + 0 * c)`, whose argument reduces to `b`, is read once for the two keys that name `f` and `b`, which admit it, and once for the two that name `f` alone, which do not; the key that names `c` too admits it with nothing read.
#[test]
fn a_form_is_read_once_for_each_set_of_locals_its_keys_name() {
    let [f, b, c] = [0, 1, 2].map(|index| Free::local(index, None));
    let at = |argument: Term| Term::apply(Term::free_var(&f), [argument]);
    let sum = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_add(left, right));
    let dropped = Term::intrinsic(Intrinsic::nat_mul(nat(0), Term::free_var(&c)));
    let form = at(sum(Term::free_var(&b), dropped));
    let keys = [
        at(Term::free_var(&b)),
        at(nat(1)),
        at(sum(Term::free_var(&b), Term::free_var(&c))),
        at(sum(Term::free_var(&b), nat(1))),
        at(nat(2)),
    ];
    let admits = [true, false, true, true, false];
    let holds = nat(1);

    for reversed in [false, true] {
        let mut put = keys.iter().zip(admits).collect::<Vec<_>>();
        if reversed {
            put.reverse();
        }
        let admitting = put
            .iter()
            .enumerate()
            .filter(|(_, (_, admits))| *admits)
            .map(|(at, _)| at)
            .collect::<Vec<_>>();
        let mut reducer = Counting {
            reduct: Term::free_var(&b),
            read: 0,
        };

        let asked = put
            .iter()
            .map(|(key, _)| assumed(0, key, &holds))
            .collect::<Vec<_>>();
        let together = could_answer(&mut reducer, &asked, &[], &[], &form, &[]);
        assert_eq!(together, Ok(admitting), "reversed: {reversed}");
        assert_eq!(reducer.read, 2, "reversed: {reversed}");
    }

    for (key, admits) in keys.iter().zip(admits) {
        let mut reducer = Counting {
            reduct: Term::free_var(&b),
            read: 0,
        };
        let alone = could_answer(
            &mut reducer,
            &[assumed(0, key, &holds)],
            &[],
            &[],
            &form,
            &[],
        );
        assert_eq!(alone.map(|admitted| !admitted.is_empty()), Ok(admits));
    }
}

/// An equation whose value names no binder and is written out leaves the filter as it was: a guard's case, a number. One whose value names a binder may not, nor one that stands for a term read on, though it names none.
#[test]
fn an_equation_that_names_no_binder_leaves_the_filter_as_it_was() {
    let k = Free::local(0, None);
    let found = Term::instance(
        Global::Authored(Authored::from(["found"])),
        Universes::default(),
    );
    let reducer = Counting {
        reduct: nat(0),
        read: 0,
    };

    for value in [Term::intrinsic(Intrinsic::Bool(true)), nat(3)] {
        assert!(leaves_the_filter(&reducer, &value), "{value:?}");
    }
    for value in [
        Term::free_var(&k),
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&k), nat(1))),
        found,
    ] {
        assert!(!leaves_the_filter(&reducer, &value), "{value:?}");
    }
}

/// A form is told by a key that names every binder it does but its proofs, and one over another binder is left to what the equations in view bring in.
#[test]
fn a_form_is_told_by_a_key_that_names_all_it_does() {
    let [n, k] = [0, 1].map(|index| Free::local(index, None));
    let past =
        |name: &Free, by: usize| Term::intrinsic(Intrinsic::nat_add(Term::free_var(name), nat(by)));
    let (over_n, holds) = (past(&n, 1), nat(1));
    let asked = [assumed(0, &over_n, &holds)];
    let reducer = Counting {
        reduct: nat(0),
        read: 0,
    };

    assert_eq!(
        told_by_their_keys(&reducer, &asked, &past(&n, 3), &[]),
        Some(vec![0])
    );
    assert_eq!(
        told_by_their_keys(&reducer, &asked, &past(&k, 3), &[k]),
        Some(vec![0])
    );
    assert_eq!(
        told_by_their_keys(&reducer, &asked, &past(&k, 3), &[]),
        None
    );
}
