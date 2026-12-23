//! One module for each sentence of the rule: it would answer wrong, or never settle, were the sentence left out, and beside it is a control the judgment accepts. A write is proposed at every `into`.

use {
    super::{test_support::*, *},
    crate::{Literal, test_support::halt},
    curios_abi::{ForeignFunction, WireLeaf, WireReturn, WireSignature, WireType},
    curios_num::Natural,
    std::sync::Arc,
};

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

/// The list stands in a row that holds a word first and no tag, and is read back out of it where that word is 0.
#[test]
fn a_test_of_a_word_says_nothing_of_a_constructor() {
    let module = |shared: bool| {
        let mut m = Forged::new();
        let (first, word) = (m.number(1), m.number(0));
        let list = m.list("list", vec![first]);
        let (row, u) = m.untagged("u", word, list.clone(), shared);
        let word = m.op("word", Intrinsic::RowGet(row, 0), vec![u.clone()]);
        let written = |m: &mut Forged| {
            let read = m.op("read", Intrinsic::RowGet(row, 1), vec![u.clone()]);
            let set = m.set_in_place("set", &read, nat(0), nat(2));
            let last = m.element("last", if shared { &list } else { &set }, nat(0));
            m.end(halt(vec![last]));
        };
        m.choose(&word, |m| m.end(halt(vec![nat(0)])), written);
        m
    };
    refused(module(true), Reason::Held, "read", module(false));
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

/// `t2`'s constructor is one only its computed tag knows, and something else holds the first slot of an `A`: the test that finds a `B` in it does not show that slot owned.
#[test]
fn what_a_computed_constructor_stores_is_shared_whichever_one_a_test_finds() {
    let module = |stored: bool| {
        let (mut m, t1) = with_t1();
        m.shares_slot(A, 0);
        m.b("other", NONE, 9);
        let tag = m.number(B);
        let t2 = m.row("t2", tag, if stored { t1.clone() } else { NONE }, NONE, 12);
        m.is(
            &t2,
            B,
            |m| {
                let c = m.slot("c", &t2, 0);
                m.a_into("n", NONE, NONE, 13, &c);
                m.end_reading(&t1);
            },
            |m| m.end_reading(&t1),
        );
        m
    };
    refused(module(true), Reason::Held, "c", module(false));
}

/// `r` holds `t1` first and `t2` second, by each operation that moves an element from the index it was at.
#[test]
fn an_element_an_operation_moved_is_at_no_index_known() {
    for op in [
        Intrinsic::ListAppend,
        Intrinsic::ListRest,
        Intrinsic::ListConcat(2),
    ] {
        let module = |read_after: bool| {
            let (mut m, t1) = with_t1();
            let t2 = m.a("t2", NONE, NONE, 12);
            let (r, at) = match op {
                Intrinsic::ListAppend => {
                    let l = m.list("l", vec![t1]);
                    (m.op("r", op, vec![l, t2.clone()]), 1)
                }
                Intrinsic::ListRest => {
                    let l = m.list("l", vec![t1, t2.clone()]);
                    (m.op("r", op, vec![l, nat(1)]), 0)
                }
                _ => {
                    let (first, second) = (
                        m.list("first", vec![t1]),
                        m.list("second", vec![t2.clone()]),
                    );
                    (m.op("r", op, vec![first, second]), 1)
                }
            };
            let x = m.element("x", &r, nat(at));
            let n = m.a_into("n", NONE, NONE, 13, &x);
            m.end_reading(if read_after { &t2 } else { &n });
            m
        };
        refused(module(true), Reason::Lost, "t2", module(false));
    }
}

/// What `t2` is written into is then held by something else, and with it the element the write stores and the one it leaves.
#[test]
fn what_a_shared_write_makes_shares_all_it_holds() {
    for (left, listed) in [(false, true), (true, true), (true, false)] {
        let module = |held: bool| {
            let (mut m, t1) = with_t1();
            let t2 = m.a("t2", NONE, NONE, 12);
            let into = if left { &t1 } else { &t2 }.clone();
            let made = match listed {
                true => {
                    let l = m.list("l", vec![t1, nat(0)]);
                    m.set_in_place("made", &l, nat(1), t2)
                }
                false => {
                    let t3 = m.a("t3", t1, NONE, 13);
                    let c = m.slot("c", &t3, 0);
                    let number = m.number(14);
                    m.write("made", [nat(A), c, NONE, number], &t3, &[1])
                }
            };
            if held {
                m.shares(&made);
            }
            let n = m.a_into("n", NONE, NONE, 15, &into);
            if held {
                m.end_reading(&into);
            } else {
                m.end_reading(&n);
            }
            m
        };
        refused(
            module(true),
            Reason::Held,
            if left { "t1" } else { "t2" },
            module(false),
        );
    }
}

#[test]
fn what_a_shared_parameter_is_handed_is_shared() {
    let module = |handed: bool| {
        let (mut m, t1) = with_t1();
        let k = m.with(["p"], |m, _, [p]| {
            m.takes(&p, Takes::Shared);
            m.a_into("n", NONE, NONE, 12, &t1);
            m.end_reading(&p);
        });
        m.jump(k, vec![if handed { t1.clone() } else { NONE }]);
        m
    };
    refused(module(true), Reason::Held, "t1", module(false));
}

#[test]
fn what_is_lent_to_a_function_is_whole() {
    let module = |whole: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", ["p"], |m, _, [p]| {
            m.takes(&p, Takes::Lent);
            let c = m.slot("c", &p, 0);
            let number = m.number_of(&c);
            m.hand_back(number);
        });
        let t2 = m.a("t2", if whole { NONE } else { t1.clone() }, NONE, 12);
        m.a_into("n", NONE, NONE, 13, &t1);
        let answer = m.call("answer", f, vec![t2]);
        m.end(halt(vec![answer]));
        m
    };
    refused(module(false), Reason::NotWhole, "t2", module(true));
}

/// What a box answers has no name yet where it is refused.
#[test]
fn what_is_answered_from_outside_is_shared() {
    let module = |owned: bool| {
        let (mut m, t1) = with_t1();
        let held = m.boxed(t1.clone());
        let got = m.unboxed("got", &held);
        if owned {
            m.takes(&got, Takes::Owned);
            m.a_into("n", NONE, NONE, 12, &got);
        }
        m.end_reading(&t1);
        m
    };
    refused(module(true), Reason::Held, "", module(false));
}

#[test]
fn an_index_a_round_is_handed_again_is_no_longer_the_one_it_was() {
    // As above, the index a parameter of the loop itself.
    let module = |handed: bool| {
        let (mut m, t1) = with_t1();
        let (outer, b) = (m.number(0), m.number(0));
        let k = m.with(["p", "q", "i"], |m, k, [p, q, i]| {
            m.takes(&p, Takes::Lent);
            let at = if handed { i } else { outer.clone() };
            m.choose(
                &b,
                |m| {
                    let x = m.element("x", &q, at.clone());
                    let next = m.number(1);
                    m.jump(k, vec![x, q.clone(), next]);
                },
                |m| {
                    let filler = m.a("filler", NONE, NONE, 13);
                    let set = m.set("set", &q, at.clone(), filler);
                    m.a_into("n", NONE, NONE, 14, &p);
                    let read = m.element("read", &set, nat(0));
                    m.end_reading(&read);
                },
            );
        });
        let l = m.list("l", vec![t1]);
        m.jump(k, vec![NONE, l, nat(0)]);
        m
    };
    refused(module(true), Reason::Unsure, "p", module(false));
}

/// Whichever way it is held by, the first or the second to come to the join.
#[test]
fn what_something_else_holds_by_one_way_it_holds_where_they_join() {
    for first in [true, false] {
        let module = |stored: bool| {
            let (mut m, t1) = with_t1();
            let b = m.number(1);
            let held = m.boxed(nat(0));
            let k = m.with([], |m, _, []| {
                let got = m.unboxed("got", &held);
                m.a_into("n", NONE, NONE, 12, &t1);
                m.end_reading(&got);
            });
            let holds = |m: &mut Forged| {
                m.put(&held, if stored { t1.clone() } else { nat(0) });
                m.jump(k, vec![]);
            };
            let holds_not = |m: &mut Forged| {
                m.put(&held, nat(0));
                m.jump(k, vec![]);
            };
            match first {
                true => m.choose(&b, holds, holds_not),
                false => m.choose(&b, holds_not, holds),
            }
            m
        };
        refused(module(true), Reason::Held, "t1", module(false));
    }
}

/// `p` is what a box answers by one way and `t1` by the other, whichever comes to the join first.
#[test]
fn a_name_shared_by_one_way_is_shared_where_they_join() {
    for first in [true, false] {
        let module = |shared: bool| {
            let (mut m, t1) = with_t1();
            let b = m.number(1);
            let other = m.a("other", NONE, NONE, 12);
            let held = m.boxed(other);
            let got = m.unboxed("got", &held);
            let k = m.with(["p"], |m, _, [p]| {
                m.takes(&p, Takes::Lent);
                let n = m.a_into("n", NONE, NONE, 13, &p);
                m.end_reading(&n);
            });
            let hands_got = |m: &mut Forged| m.jump(k, vec![if shared { got } else { NONE }]);
            let hands_t1 = |m: &mut Forged| m.jump(k, vec![t1]);
            match first {
                true => m.choose(&b, hands_got, hands_t1),
                false => m.choose(&b, hands_t1, hands_got),
            }
            m
        };
        refused(module(true), Reason::Held, "p", module(false));
    }
}

/// A row that does not return may take a list, and reads it as it ends.
#[test]
fn what_the_end_is_handed_is_not_lost() {
    let module = |lost: bool| {
        let mut m = Forged::new();
        let first = m.number(1);
        let l = m.list("l", vec![first]);
        let set = m.set_in_place("set", &l, nat(0), nat(2));
        m.end(Node::Halt {
            function: Arc::new(ForeignFunction {
                name: "/gone".to_string(),
                signature: WireSignature {
                    params: vec![WireType::List(WireLeaf::Nat)],
                    returns: WireReturn::Never,
                },
            }),
            args: vec![if lost { l } else { set }],
        });
        m
    };
    refused(module(true), Reason::Lost, "l", module(false));
}

/// A literal past a machine word is an index too, and says of no element that it is the one written over.
#[test]
fn an_update_at_no_index_known_surely_puts_out_none() {
    let module = |known: bool| {
        let (mut m, t1) = with_t1();
        let (l, at) = match known {
            true => (m.list("l", vec![t1.clone()]), nat(0)),
            false => {
                let (first, second) = (m.list("first", vec![t1.clone()]), m.list("second", vec![]));
                let past = Atom::Literal(Literal::Nat(Natural::from(1_u64 << 32)));
                (
                    m.op("l", Intrinsic::ListConcat(2), vec![first, second]),
                    past,
                )
            }
        };
        let set = m.set("set", &l, at, nat(0));
        m.a_into("n", NONE, NONE, 12, &t1);
        let read = m.element("read", &set, nat(0));
        m.end_reading(&read);
        m
    };
    refused(module(false), Reason::Unsure, "t1", module(true));
}

/// A list of literals alone is made once for every run, and an update writes into none.
#[test]
fn a_list_every_run_shares_is_written_into_by_none() {
    let module = |constant: bool| {
        let mut m = Forged::new();
        let first = if constant { nat(1) } else { m.number(1) };
        let l = m.list("l", vec![first]);
        let set = m.set_in_place("set", &l, nat(0), nat(2));
        let last = m.element("last", &set, nat(0));
        m.end(halt(vec![last]));
        m
    };
    refused(module(true), Reason::Constant, "l", module(false));
}

#[test]
fn what_a_function_finds_in_another_is_shared() {
    let module = |captured: bool| {
        let (mut m, t1) = with_t1();
        let f = m.function("f", [], |m, _, []| {
            let own = m.a("own", NONE, NONE, 12);
            let n = m.a_into("n", NONE, NONE, 13, if captured { &t1 } else { &own });
            m.hand_back(n);
        });
        m.call("once", f, vec![]);
        m.end_reading(&t1);
        m
    };
    refused(module(true), Reason::Held, "t1", module(false));
}

#[test]
fn an_element_at_no_index_known_is_no_one_object() {
    let module = |joined: bool| {
        let (mut m, t1) = with_t1();
        let t2 = m.a("t2", NONE, NONE, 12);
        let r = match joined {
            true => {
                let first = m.list("first", vec![t1.clone()]);
                let second = m.list("second", vec![t2]);
                m.op("r", Intrinsic::ListConcat(2), vec![first, second])
            }
            false => m.list("r", vec![t1.clone(), t2]),
        };
        m.a_into("n", NONE, NONE, 13, &t1);
        let read = m.element("read", &r, nat(1));
        m.end_reading(&read);
        m
    };
    refused(module(true), Reason::Unsure, "t1", module(false));
}

#[test]
fn what_stands_below_where_a_place_is_cut_is_no_one_object() {
    let module = |deep: usize| {
        let (mut m, t1) = with_t1();
        let mut holder = t1.clone();
        for _ in 0..deep {
            holder = m.a("holder", holder, NONE, 12);
        }
        let k = m.with([], |m, _, []| {
            m.a_into("n", NONE, NONE, 13, &t1);
            m.end_reading(&holder);
        });
        m.jump(k, vec![]);
        m
    };
    refused(module(4), Reason::Unsure, "t1", module(1));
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

/// By each way a round comes to an object nothing else holds: it makes one, is handed one, is answered one, or drops one off a list.
#[test]
fn what_a_round_comes_to_again_is_not_what_it_came_to_the_round_before() {
    for way in ["made", "handed", "answered", "dropped"] {
        let mut m = Forged::new();
        let b = m.number(0);
        let make = m.function("make", [], |m, _, []| {
            let answer = m.a("answer", NONE, NONE, 10);
            m.hand_back(answer);
        });
        let k = m.with(["q", "p"], |m, k, [q, p]| {
            m.takes(&p, Takes::Lent);
            let now = match way {
                "made" => m.a("now", NONE, NONE, 11),
                "handed" => q,
                "answered" => {
                    let now = m.call("now", make, vec![]);
                    m.takes(&now, Takes::Lent);
                    now
                }
                _ => {
                    let dropped = m.a("dropped", NONE, NONE, 11);
                    let l = m.list("l", vec![dropped]);
                    let now = m.element("now", &l, nat(0));
                    m.op("rest", Intrinsic::ListRest, vec![l, nat(1)]);
                    now
                }
            };
            m.choose(
                &b,
                |m| {
                    let next = m.a("next", NONE, NONE, 14);
                    m.jump(k, vec![next, now.clone()]);
                },
                |m| {
                    m.a_into("n", NONE, NONE, 12, &now);
                    m.end_reading(&p);
                },
            );
        });
        let (first, before) = (m.a("first", NONE, NONE, 13), m.a("before", NONE, NONE, 15));
        m.jump(k, vec![first, before]);
        accepted(m);
    }
}
