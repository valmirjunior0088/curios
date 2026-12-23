//! One module for each sentence of the rule: it would answer wrong, or never settle, were the sentence left out, and beside it is a control the judgment accepts. A write is proposed at every `into`.

use super::{test_support::*, *};

#[test]
fn what_is_known_below_an_object_goes_where_it_goes() {
    let module = |deep: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", t1, NONE, 12);
        let t3 = m.a("t3", NONE, t2, 13);
        let d = m.slot("d", &t3, 1);
        let c = m.slot("c", &d, 0);
        let n = m.a_into("n", c, NONE, 14, &t3);
        let into = match deep {
            true => m.slot("e", &d, 0),
            false => d,
        };
        m.a_into("m", NONE, NONE, 15, &into);
        let held = m.slot("held", &n, 0);
        m.end_reading(&held);
        m
    };
    refused(module(true), Reason::Lost, "e", module(false));
}

#[test]
fn what_only_may_stand_where_a_lift_was_also_stays() {
    let module = |boxed: bool| {
        let (mut m, t1) = with_t1();
        let (i, j) = (m.number(1), m.number(1));
        let t2 = m.a("t2", t1, NONE, 12);
        let l = m.list("l", vec![nat(0), t2]);
        let at_i = m.element("at_i", &l, i);
        let part = m.slot("part", &at_i, 0);
        let held = boxed.then(|| m.boxed(part));
        let x = m.element("x", &l, j);
        let c = m.slot("c", &x, 0);
        m.a("y", x, NONE, 13);
        let n = m.a_into("m", NONE, NONE, 14, &c);
        let read = match held {
            Some(held) => m.unboxed("got", &held),
            None => n,
        };
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Held, "c", module(false));
}

#[test]
fn one_node_takes_an_object_once() {
    let module = |twice: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, NONE, 12);
        let l = m.list("l", vec![t1.clone(), if twice { t1 } else { t2 }]);
        let first = m.element("first", &l, nat(0));
        m.a_into("n", NONE, NONE, 13, &first);
        let second = m.element("second", &l, nat(1));
        m.end_reading(&second);
        m
    };
    refused(module(true), Reason::Twice, "t1", module(false));
}

#[test]
fn what_an_earlier_round_made_is_no_one_object() {
    let module = |handed_on: bool| {
        let (mut m, t1) = with_t1();
        let first = m.number(0);
        let held = m.boxed(first);
        let k = m.with(["p", "q"], |m, k, [p, q]| {
            m.takes(&q, Takes::Lent);
            let b = m.unboxed("b", &held);
            let c = m.slot("c", &p, 1);
            m.a_into("n", NONE, NONE, 13, &p);
            m.choose(
                &b,
                |m| {
                    m.a_into("m", NONE, NONE, 16, &q);
                    let got = m.unboxed("got", &held);
                    m.end_reading(&got);
                },
                |m| {
                    m.put(&held, c.clone());
                    let below = m.a("below", NONE, NONE, 14);
                    let next = m.a("next", NONE, below, 15);
                    m.jump(k, vec![next, if handed_on { c } else { NONE }]);
                },
            );
        });
        let t2 = m.a("t2", NONE, t1, 12);
        m.jump(k, vec![t2, NONE]);
        m
    };
    refused(module(true), Reason::Unsure, "q", module(false));
}

#[test]
fn a_slot_a_write_keeps_is_shown_by_its_read() {
    let module = |shown: bool| {
        let (mut m, t1) = with_t1();
        let b = m.number(1);
        let t2 = m.a("t2", NONE, t1, 12);
        let c = m.slot("c", &t2, 1);
        let k = m.with(["p"], |m, _, [p]| {
            m.takes(&p, Takes::Lent);
            let number = m.number(13);
            let stored = if shown { c.clone() } else { p };
            let n = m.write("n", [nat(A), NONE, stored, number], &t2, &[2]);
            let kept = m.slot("kept", &n, 1);
            m.end_reading(&kept);
        });
        m.choose(
            &b,
            |m| m.jump(k, vec![c.clone()]),
            |m| m.jump(k, vec![NONE]),
        );
        m
    };
    refused(module(false), Reason::NotKept, "t2", module(true));
}

#[test]
fn a_number_a_write_keeps_is_shown_by_its_read() {
    let module = |shown: bool| {
        let (mut m, t1) = with_t1();
        let number = match shown {
            true => m.number_of(&t1),
            false => m.number(13),
        };
        let n = m.write("n", [nat(A), NONE, NONE, number], &t1, &[3]);
        m.end_reading(&n);
        m
    };
    refused(module(false), Reason::NotKept, "t1", module(true));
}

#[test]
fn a_name_once_lost_is_not_found_again() {
    let module = |known: bool| {
        let (mut m, t1) = with_t1();
        let (i, j) = match known {
            true => (nat(0), nat(1)),
            false => (m.number(0), m.number(1)),
        };
        let t2 = m.a("t2", NONE, NONE, 12);
        let l = m.list("l", vec![t1, t2]);
        let x = m.element("x", &l, i.clone());
        let y = m.element("y", &l, j);
        let n = m.a_into("n", NONE, NONE, 13, &x);
        m.set("m", &l, i, n);
        m.end_reading(&y);
        m
    };
    refused(module(false), Reason::Lost, "y", module(true));
}

#[test]
fn a_lift_is_out_of_one_place() {
    let module = |one: bool| {
        let (mut m, t1) = with_t1();
        let b = m.number(1);
        let t2 = m.a("t2", NONE, t1, 12);
        let c = m.slot("c", &t2, 1);
        let q = m.slot("q", &t2, 1);
        let k = m.with(["p"], |m, _, [p]| {
            m.takes(&p, Takes::Lent);
            let y = m.a("y", p, NONE, 13);
            m.a_into("m", NONE, NONE, 14, &q);
            let held = m.slot("held", &y, 0);
            m.end_reading(&held);
        });
        m.choose(
            &b,
            |m| m.jump(k, vec![t2.clone()]),
            |m| m.jump(k, vec![if one { t2.clone() } else { c }]),
        );
        m
    };
    refused(module(false), Reason::Unsure, "p", module(true));
}

#[test]
fn what_something_else_holds_is_not_lifted() {
    let module = |listed: bool| {
        let (mut m, t1) = with_t1();
        let l = m.list("l", vec![if listed { t1.clone() } else { nat(0) }]);
        m.shares(&l);
        m.a_into("n", NONE, NONE, 12, &t1);
        let read = m.element("read", &l, nat(0));
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Held, "t1", module(false));
}

#[test]
fn what_is_handed_on_is_whole() {
    let module = |whole: bool| {
        let mut m = Forged::new();
        let f = m.function("f", [], |m, _, []| {
            let t1 = m.a("t1", NONE, NONE, 11);
            let t2 = m.a("t2", t1.clone(), NONE, 12);
            let n = m.a_into("n", NONE, NONE, 13, &t1);
            m.hand_back(if whole { n } else { t2 });
        });
        let answer = m.call("answer", f, vec![]);
        m.end_reading(&answer);
        m
    };
    refused(module(false), Reason::NotWhole, "t2", module(true));
}

#[test]
fn what_is_lent_is_not_lifted() {
    let module = |lent: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, _, [p]| {
            if lent {
                m.takes(&p, Takes::Lent);
            }
            let n = m.a_into("n", NONE, NONE, 12, &p);
            m.hand_back(n);
        });
        let answer = m.call("answer", f, vec![t1.clone()]);
        m.end_reading(if lent { &t1 } else { &answer });
        m
    };
    refused(module(true), Reason::Lent, "p", module(false));
}

/// `t1` stored in the second slot of `t2` and read back out of it, under a test of `t2`'s tag where `tested`, then written into; what is read last is `t1` where that slot is stated shared.
fn read_out_of_a_slot(shared: bool, tested: bool) -> Forged {
    let (mut m, t1) = with_t1();
    if shared {
        m.shares_slot(A, 1);
    }
    let other = m.b("other", NONE, 9);
    let t2 = m.a("t2", NONE, t1.clone(), 12);
    let rest = |m: &mut Forged| {
        let c = m.slot("c", &t2, 1);
        let n = m.a_into("n", NONE, NONE, 13, &c);
        m.end_reading(if shared { &t1 } else { &n });
    };
    match tested {
        true => m.is(&t2, A, rest, |m| m.end_reading(&other)),
        false => rest(&mut m),
    }
    m
}

#[test]
fn a_shared_slot_answers_what_something_else_holds() {
    refused(
        read_out_of_a_slot(true, true),
        Reason::Held,
        "c",
        read_out_of_a_slot(false, true),
    );
}

#[test]
fn a_slot_shared_under_one_constructor_is_so_where_none_is_known() {
    refused(
        read_out_of_a_slot(true, false),
        Reason::Held,
        "c",
        read_out_of_a_slot(false, false),
    );
}

#[test]
fn what_a_computed_constructor_stores_is_shared_where_one_shares_the_slot() {
    // The constructor `B` is one that a construction names, or only a test of the tag does.
    for named in [true, false] {
        let module = |stored: bool| {
            let (mut m, t1) = with_t1();
            m.shares_slot(A, 0);
            if named {
                m.b("other", NONE, 9);
            }
            let tag = m.number(1);
            let t2 = m.row("t2", tag, if stored { t1.clone() } else { NONE }, NONE, 12);
            let into_t1 = |m: &mut Forged| {
                let c = m.slot("c", &t2, 0);
                m.a_into("n", NONE, NONE, 13, &t1);
                m.end_reading(&c);
            };
            let into_c = |m: &mut Forged| {
                let c = m.slot("c", &t2, 0);
                m.a_into("n", NONE, NONE, 13, &c);
                m.end_reading(&t1);
            };
            m.is(&t2, A, into_t1, into_c);
            m
        };
        refused(module(true), Reason::Held, "t1", module(false));
        assert!(
            module(true)
                .refusals()
                .contains(&(Reason::Held, "c".into()))
        );
    }
}

#[test]
fn a_read_that_may_answer_what_is_shared_still_reads_what_is_lent() {
    let module = |answered: bool| {
        let (mut m, t1) = with_t1();
        m.shares_slot(A, 0);
        let f = m.function("f", ["p"], |m, f, [p]| {
            m.takes(&p, Takes::Lent);
            m.answers(f, HandedBack::Shared);
            let r = m.slot("r", &p, 0);
            let number = m.number_of(&r);
            m.hand_back(if answered { r } else { number });
        });
        let t2 = m.b("t2", t1.clone(), 12);
        let c = m.call("c", f, vec![t2]);
        m.takes(&c, Takes::Shared);
        let n = m.a_into("n", NONE, NONE, 13, &t1);
        m.end_reading(if answered { &c } else { &n });
        m
    };
    refused(module(true), Reason::Lent, "r", module(false));
}

#[test]
fn a_kept_slot_stated_otherwise_under_the_new_constructor_is_shared() {
    let module = |shared: bool| {
        let (mut m, t1) = with_t1();
        if shared {
            m.shares_slot(A, 0);
        }
        let t2 = m.a("t2", t1.clone(), NONE, 12);
        let c = m.slot("c", &t2, 0);
        let number = m.number(13);
        let n = m.write("n", [nat(B), c, NONE, number], &t2, &[1]);
        m.is(
            &n,
            B,
            |m| {
                let e = m.slot("e", &n, 0);
                let written = m.a_into("m", NONE, NONE, 14, &e);
                m.end_reading(if shared { &t1 } else { &written });
            },
            |m| m.end_reading(&n),
        );
        m
    };
    refused(module(true), Reason::Held, "e", module(false));
}

#[test]
fn a_kept_tag_is_shown_by_a_test() {
    let module = |kept: &[usize]| {
        let (mut m, t1) = with_t1();
        let number = m.number(12);
        let n = m.write("n", [nat(B), NONE, NONE, number], &t1, kept);
        m.end_reading(&n);
        m
    };
    refused(module(&[0]), Reason::NotKept, "t1", module(&[]));
}

#[test]
fn no_constant_is_written() {
    let module = |constant: bool| {
        let (mut m, t1) = with_t1();
        let fixed = m.row_of("fixed", [nat(A), NONE, NONE, nat(5)]);
        let held = m.boxed(fixed.clone());
        let t2 = m.a("t2", if constant { fixed } else { t1 }, NONE, 12);
        let c = m.slot("c", &t2, 0);
        m.a_into("n", NONE, NONE, 13, &c);
        let got = m.unboxed("got", &held);
        m.end_reading(&got);
        m
    };
    refused(module(true), Reason::Constant, "c", module(false));
}

#[test]
fn a_list_an_operation_took_is_lost() {
    let module = |after: bool| {
        let (mut m, t1) = with_t1();
        let l = m.list("l", vec![t1]);
        let written = m.set_in_place("m", &l, nat(0), nat(0));
        let read = m.element("read", if after { &l } else { &written }, nat(0));
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Lost, "l", module(false));
}

#[test]
fn the_head_a_rest_leaves_behind_may_be_any_element_read() {
    let module = |known: bool| {
        let (mut m, t1) = with_t1();
        let i = if known { nat(1) } else { m.number(0) };
        let t2 = m.a("t2", NONE, NONE, 12);
        let l = m.list("l", vec![t1, t2]);
        let y = m.element("y", &l, i);
        let h = m.element("h", &l, nat(0));
        m.op("r", Intrinsic::ListRest, vec![l, nat(1)]);
        m.a_into("n", NONE, NONE, 13, &h);
        m.end_reading(&y);
        m
    };
    refused(module(false), Reason::Lost, "y", module(true));
}

#[test]
fn an_accessor_answers_as_a_read_does() {
    let module = |shared: bool| {
        let (mut m, t1) = with_t1();
        if shared {
            m.shares_slot(A, 1);
        }
        let f = m.function("f", ["p"], |m, f, [p]| {
            m.takes(&p, Takes::Lent);
            m.answers_slot(f, 1);
            let answer = m.slot("answer", &p, 1);
            m.hand_back(answer);
        });
        let t2 = m.a("t2", NONE, t1.clone(), 12);
        let c = m.call("c", f, vec![t2]);
        m.takes(&c, Takes::Lent);
        let n = m.a_into("n", NONE, NONE, 13, &c);
        m.end_reading(if shared { &t1 } else { &n });
        m
    };
    refused(module(true), Reason::Held, "c", module(false));
}

#[test]
fn an_accessors_answer_is_the_read_it_is_stated_to_be() {
    let module = |slot: usize| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, f, [p]| {
            m.takes(&p, Takes::Lent);
            m.answers_slot(f, 1);
            let answer = m.slot("answer", &p, slot);
            m.hand_back(answer);
        });
        let t2 = m.a("t2", NONE, t1, 12);
        let c = m.call("c", f, vec![t2]);
        m.takes(&c, Takes::Lent);
        let n = m.a_into("n", NONE, NONE, 13, &c);
        m.end_reading(&n);
        m
    };
    refused(module(0), Reason::NotRead, "answer", module(1));
}

#[test]
fn a_place_that_goes_deeper_each_round_is_cut() {
    let mut m = Forged::new();
    m.shares_slot(A, 0);
    let k = m.with(["p"], |m, k, [p]| {
        m.takes(&p, Takes::Lent);
        let n = m.a("n", NONE, p.clone(), 11);
        m.a("m", p, NONE, 12);
        m.jump(k, vec![n]);
    });
    m.jump(k, vec![NONE]);
    accepted(m);
}

#[test]
fn a_place_cut_short_takes_in_where_it_is_cut() {
    let module = |boxed: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, t1.clone(), 12);
        let t3 = m.a("t3", t2, NONE, 20);
        let t4 = m.a("t4", t3, NONE, 21);
        let t5 = m.a("t5", t4, NONE, 22);
        let held = boxed.then(|| m.boxed(t1));
        let k = m.with(["p"], |m, _, [p]| {
            m.takes(&p, Takes::Lent);
            let one = m.slot("one", &t5, 0);
            let two = m.slot("two", &one, 0);
            let x = m.slot("x", &two, 0);
            let y = m.slot("y", &x, 1);
            m.a_into("n", NONE, NONE, 13, &x);
            let written = m.a_into("m", NONE, NONE, 14, &y);
            let read = match &held {
                Some(held) => m.unboxed("got", held),
                None => written,
            };
            m.end_reading(&read);
        });
        m.jump(k, vec![NONE]);
        m
    };
    refused(module(true), Reason::Held, "x", module(false));
}

#[test]
fn a_walk_down_one_child_leaves_the_other_to_be_written() {
    let module = |other: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.b("t2", NONE, 12);
        let t3 = m.a("t3", t1, t2, 13);
        let c = m.slot("c", &t3, if other { 0 } else { 1 });
        let k = m.with(["p"], |m, k, [p]| {
            m.takes(&p, Takes::Lent);
            m.is(
                &p,
                A,
                |m| {
                    let next = m.slot("next", &p, 1);
                    m.jump(k, vec![next]);
                },
                |m| {
                    m.a_into("n", NONE, NONE, 14, &c);
                    m.end_reading(&p);
                },
            );
        });
        m.jump(k, vec![t3]);
        m
    };
    refused(module(false), Reason::Lost, "p", module(true));
}

#[test]
fn what_only_may_stand_where_an_element_was_lifted_is_left_in_the_list_too() {
    let module = |boxed: bool| {
        let (mut m, t1) = with_t1();
        let (i, j) = (m.number(0), m.number(1));
        let t2 = m.a("t2", t1, NONE, 12);
        let t3 = m.a("t3", NONE, NONE, 13);
        let l = m.list("l", vec![t2, t3]);
        let x = m.element("x", &l, i.clone());
        let part = m.slot("part", &x, 0);
        let held = boxed.then(|| m.boxed(part));
        let y = m.element("y", &l, j.clone());
        m.a("taken", y, NONE, 14);
        let filler = m.a("filler", NONE, NONE, 15);
        let set = m.set("set", &l, j, filler);
        let z = m.element("z", &set, i);
        let c = m.slot("c", &z, 0);
        let written = m.a_into("n", NONE, NONE, 16, &c);
        let read = match held {
            Some(held) => m.unboxed("got", &held),
            None => written,
        };
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Held, "c", module(false));
}

#[test]
fn an_index_a_round_binds_again_is_no_longer_the_one_it_was() {
    // `p` is the element the round before read at the index `i` was then, and the update is at the index `i` is now.
    let module = |again: bool| {
        let (mut m, t1) = with_t1();
        let outer = m.number(0);
        let b = m.number(0);
        let k = m.with(["p", "q"], |m, k, [p, q]| {
            m.takes(&p, Takes::Lent);
            let i = if again { m.number(0) } else { outer.clone() };
            m.choose(
                &b,
                |m| {
                    let x = m.element("x", &q, i.clone());
                    m.jump(k, vec![x, q.clone()]);
                },
                |m| {
                    let filler = m.a("filler", NONE, NONE, 13);
                    let set = m.set("set", &q, i.clone(), filler);
                    m.a_into("n", NONE, NONE, 14, &p);
                    let read = m.element("read", &set, nat(0));
                    m.end_reading(&read);
                },
            );
        });
        let l = m.list("l", vec![t1]);
        m.jump(k, vec![NONE, l]);
        m
    };
    refused(module(true), Reason::Unsure, "p", module(false));
}

#[test]
fn a_name_cut_short_is_lost_with_anything_below_where_it_is_cut() {
    let module = |after: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, t1, 12);
        let t3 = m.a("t3", t2, NONE, 20);
        let t4 = m.a("t4", t3, NONE, 21);
        let t5 = m.a("t5", t4, NONE, 22);
        let down = |m: &mut Forged, last: &str| {
            let one = m.slot("one", &t5, 0);
            let two = m.slot("two", &one, 0);
            let three = m.slot("three", &two, 0);
            m.slot(last, &three, 1)
        };
        let c = down(&mut m, "c");
        let k = m.with([], |m, _, []| {
            let y = down(m, "y");
            if !after {
                m.number_of(&c);
            }
            let n = m.a_into("n", NONE, NONE, 13, &y);
            m.end_reading(if after { &c } else { &n });
        });
        m.jump(k, vec![]);
        m
    };
    refused(module(true), Reason::Lost, "c", module(false));
}

#[test]
fn what_is_handed_on_has_no_part_something_else_holds() {
    let module = |boxed: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, _, [p]| {
            let c = m.slot("c", &p, 1);
            let n = m.a_into("n", NONE, NONE, 13, &c);
            m.hand_back(n);
        });
        let t2 = m.a("t2", NONE, t1.clone(), 12);
        let held = boxed.then(|| m.boxed(t1));
        let answer = m.call("answer", f, vec![t2]);
        let read = match held {
            Some(held) => m.unboxed("got", &held),
            None => answer,
        };
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::PartHeld, "t2", module(false));
}

#[test]
fn what_a_node_makes_again_is_not_what_it_made_the_round_before() {
    let mut m = Forged::new();
    let b = m.number(0);
    let k = m.with(["p"], |m, k, [p]| {
        m.takes(&p, Takes::Lent);
        let made = m.a("made", NONE, NONE, 11);
        m.choose(
            &b,
            |m| m.jump(k, vec![made.clone()]),
            |m| {
                m.a_into("n", NONE, NONE, 12, &made);
                m.end_reading(&p);
            },
        );
    });
    let first = m.a("first", NONE, NONE, 13);
    m.jump(k, vec![first]);
    accepted(m);
}
