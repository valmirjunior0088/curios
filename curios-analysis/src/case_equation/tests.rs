//! The recording rule on each kind of spelling it is asked about, how often the filter reads a form for its keys, and the arm a stuck dispatch takes by what its keys' tests are decided as.

use {
    super::*,
    curios_common::Qualifier,
    curios_core::{
        Cost, Free, Global, Hearing, Intrinsic, Keyed, Keys, Member, Nat, ReduceError, Reducer,
        Term, Universes,
    },
    std::{convert::Infallible, rc::Rc},
};

fn nat(n: usize) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n)))
}

#[test]
fn a_spelling_that_mentions_a_local_carries_an_equation() {
    let n = Free::local(0, Some("n"));

    assert!(records_case_equation(&Term::intrinsic(Intrinsic::nat_lt(
        Term::free_var(&n),
        nat(2)
    ))));
}

#[test]
fn a_closed_spelling_carries_none() {
    assert!(!records_case_equation(&Term::intrinsic(Intrinsic::nat_lt(
        nat(3),
        nat(2)
    ))));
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

// `p.0` as a value always read through it, and as one that is not: a sum of others, and a sum that holds it beneath a field read, which an arm may answer.
#[test]
fn a_scrutinee_stands_for_no_value_always_read_through_it() {
    let field = |binder: u64| Term::proj(Term::free_var(&Free::local(binder, None)), 0);
    let (key, other) = (field(0), field(1));
    let sum = |left: &Term, right: &Term| {
        Term::intrinsic(Intrinsic::nat_add(left.clone(), right.clone()))
    };
    let recorded = |value: &Term| recorded_equation(&key, value, |_| None, Term::eq);

    for circle in [
        sum(&key, &other),
        sum(&nat(1), &sum(&other, &key)),
        Term::intrinsic(Intrinsic::nat_sub(other.clone(), key.clone())),
        Term::intrinsic(Intrinsic::NatDiv {
            dividend: key.clone(),
            divisor: nat(2),
            non_zero: other.clone(),
        }),
    ] {
        assert_eq!(recorded(&circle), None, "{circle:?}");
    }
    for read in [
        sum(&other, &nat(1)),
        sum(&other, &Term::proj(key.clone(), 1)),
    ] {
        assert_eq!(recorded(&read), Some((key.clone(), read.clone())));
    }
}

#[test]
fn a_top_level_name_carries_none() {
    let flag = Global::Authored(Qualifier::from(["flag"]));

    assert!(!records_case_equation(&Term::instance(
        flag,
        Universes::default()
    )));
    assert!(!records_case_equation(&Term::proj(
        Term::instance(flag, Universes::default()),
        0
    )));
}

/// A reducer that reads every part as `reduct` and counts the parts it reads, and to which no part is a proof.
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

        let together = could_answer(&mut reducer, put.iter().map(|(key, _)| *key), &form, &[]);
        assert_eq!(together, Ok(admitting), "reversed: {reversed}");
        assert_eq!(reducer.read, 2, "reversed: {reversed}");
    }

    for (key, admits) in keys.iter().zip(admits) {
        let mut reducer = Counting {
            reduct: Term::free_var(&b),
            read: 0,
        };
        let alone = could_answer(&mut reducer, [key], &form, &[]);
        assert_eq!(alone.map(|admitted| !admitted.is_empty()), Ok(admits));
    }
}
