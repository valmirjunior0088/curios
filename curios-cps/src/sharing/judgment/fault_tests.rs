//! One module for each way a value was once written while something still named it, beside a control the judgment accepts, and the ways the rule's own modules reach only in part.

use super::{test_support::*, *};

#[test]
fn a_slot_a_loop_reads_again_names_what_the_last_round_wrote() {
    let module = |again: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, t1, 12);
        let k = m.with([], |m, k, []| {
            let c = m.slot("c", &t2, 1);
            let n = m.a_into("n", NONE, NONE, 13, &c);
            match again {
                true => m.jump(k, vec![]),
                false => m.end_reading(&n),
            }
        });
        m.jump(k, vec![]);
        m
    };
    refused(module(true), Reason::Lost, "c", module(false));
}

#[test]
fn a_field_is_lost_with_the_value_handed_on() {
    let module = |after: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, _, [p]| m.hand_back(p));
        let t2 = m.a("t2", NONE, t1, 12);
        let c = m.slot("c", &t2, 1);
        if !after {
            m.number_of(&c);
        }
        let answer = m.call("answer", f, vec![t2]);
        m.end_reading(if after { &c } else { &answer });
        m
    };
    refused(module(true), Reason::Lost, "c", module(false));
}

#[test]
fn a_lent_name_a_second_jump_hands_on_names_one_object() {
    let module = |after: bool| {
        let (mut m, t1) = with_t1();
        let last = m.with(["q"], |m, _, [q]| {
            m.takes(&q, Takes::Lent);
            if !after {
                m.number_of(&q);
            }
            let n = m.a_into("n", NONE, NONE, 12, &t1);
            m.end_reading(if after { &q } else { &n });
        });
        let first = m.with(["p"], |m, _, [p]| {
            m.takes(&p, Takes::Lent);
            m.jump(last, vec![p]);
        });
        m.jump(first, vec![t1]);
        m
    };
    refused(module(true), Reason::Lost, "q", module(false));
}

#[test]
fn a_part_held_under_another_name_is_not_written() {
    let holders: [fn(&mut Forged, &Atom); 4] = [
        |m, part| {
            m.boxed(part.clone());
        },
        |m, part| {
            m.captured(part);
        },
        |m, part| {
            let held = m.a("held", part.clone(), NONE, 20);
            m.shares(&held);
        },
        |m, part| {
            let f = m.function("keep", ["kept"], |m, _, [kept]| {
                m.takes(&kept, Takes::Shared);
                m.hand_back(nat(0));
            });
            m.call("none", f, vec![part.clone()]);
        },
    ];
    for hold in holders {
        let module = |held: bool| {
            let (mut m, t1) = with_t1();
            let t2 = m.a("t2", NONE, t1, 12);
            let c = m.slot("c", &t2, 1);
            if held {
                hold(&mut m, &c);
            }
            let n = m.a_into("n", NONE, NONE, 13, &c);
            m.end_reading(&n);
            m
        };
        refused(module(true), Reason::Held, "c", module(false));
    }
}

#[test]
fn a_part_written_is_read_through_its_holder_by_nothing() {
    let module = |after: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, t1, 12);
        let c = m.slot("c", &t2, 1);
        let n = m.a_into("n", NONE, NONE, 13, &c);
        let read = match after {
            true => m.slot("read", &t2, 1),
            false => n,
        };
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Lost, "read", module(false));
}

#[test]
fn a_second_read_of_an_element_names_what_the_first_wrote() {
    let module = |same: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, NONE, 12);
        let l = m.list("l", vec![t1, t2]);
        let one = m.element("one", &l, nat(0));
        let other = m.element("other", &l, nat(if same { 0 } else { 1 }));
        m.a_into("n", NONE, NONE, 13, &one);
        m.end_reading(&other);
        m
    };
    refused(module(true), Reason::Lost, "other", module(false));
}

#[test]
fn a_value_is_not_stored_in_itself() {
    let module = |itself: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, NONE, 12);
        let stored = if itself { t1.clone() } else { t2 };
        let n = m.a_into("n", stored, NONE, 13, &t1);
        m.end_reading(&n);
        m
    };
    refused(module(true), Reason::Lost, "t1", module(false));
}

#[test]
fn a_mark_above_or_below_what_a_jump_takes_goes_with_it() {
    // The box holds the object a parameter takes, the one it stands in, or a part of it, which is then written.
    for held in ["t1", "t2", "t3"] {
        let module = |boxed: bool| {
            let (mut m, t1) = with_t1();
            let t2 = m.a("t2", NONE, t1.clone(), 12);
            let t3 = m.a("t3", NONE, t2.clone(), 13);
            if boxed {
                m.boxed(match held {
                    "t1" => t1,
                    "t2" => t2.clone(),
                    _ => t3.clone(),
                });
            }
            let k = m.with(["p"], |m, _, [p]| {
                let c = m.slot("c", &p, 1);
                let n = m.a_into("n", NONE, NONE, 14, &c);
                m.end_reading(&n);
            });
            let given = m.slot("given", &t3, 1);
            m.jump(k, vec![given]);
            m
        };
        let name = if held == "t1" { "c" } else { "given" };
        refused(module(true), Reason::Held, name, module(false));
    }
}

#[test]
fn a_tuples_field_is_a_place_of_its_own() {
    let module = |same: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, NONE, 12);
        let pair = m.tuple("pair", vec![t1, t2]);
        let one = m.op("one", Intrinsic::TupleGet(0), vec![pair.clone()]);
        let at = if same { 0 } else { 1 };
        let other = m.op("other", Intrinsic::TupleGet(at), vec![pair]);
        m.a_into("n", NONE, NONE, 13, &one);
        m.end_reading(&other);
        m
    };
    refused(module(true), Reason::Lost, "other", module(false));
}

#[test]
fn what_a_call_answers_is_given_to_the_parameter_it_enters() {
    let module = |owned: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, f, [p]| {
            if !owned {
                m.takes(&p, Takes::Shared);
                m.answers(f, HandedBack::Shared);
            }
            m.hand_back(p);
        });
        let answer = m.call("answer", f, vec![t1]);
        let n = m.a_into("n", NONE, NONE, 12, &answer);
        m.end_reading(&n);
        m
    };
    let refusals = module(false).refusals();
    assert!(
        refusals.contains(&(Reason::Held, String::new())),
        "{refusals:?}"
    );
    accepted(module(true));
}
