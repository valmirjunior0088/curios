//! What the search finds that turns on how it answers a refusal, its statements its own.

use {
    super::{Reason, test_support::*},
    crate::{Atom, Intrinsic, test_support::*},
};

/// A function that hands a value to its own recursion and stores it after shares that value among what it builds, and writes into each object it takes apart all the same: which version of it a call reaches is asked of what it takes apart alone, as an insertion's key and value say nothing of the map they go into. So it is where the program reads a part of a value stored so: what is read is written into by nobody.
#[test]
fn a_value_stored_after_the_recursion_it_was_handed_to_stops_no_write() {
    for read in [false, true] {
        let mut m = Forged::new();
        let push = m.function("push", ["t", "v"], |m, push, [t, v]| {
            let held = v.clone();
            m.is(
                &t,
                A,
                |m| {
                    let next = m.slot("next", &t, 1);
                    let rest = m.call("rest", push, vec![next, v.clone()]);
                    let built = m.a("built", v, rest, 1);
                    m.hand_back(built);
                },
                |m| {
                    let last = m.b("last", held, 2);
                    m.hand_back(last);
                },
            );
        });
        let (one, two) = (m.number(1), m.number(2));
        let (v, w) = (m.tuple("v", vec![one]), m.tuple("w", vec![two]));
        let end = m.b("end", w.clone(), 3);
        let chain = m.a("chain", w, end, 4);
        let pushed = m.call("pushed", push, vec![chain, v]);
        if read {
            let held = m.slot("held", &pushed, 0);
            m.op("part", Intrinsic::TupleGet(0), vec![held]);
        }
        m.end_reading(&pushed);
        assert_eq!(
            m.found(),
            ["built into t", "last into t"],
            "a part read: {read}"
        );
    }
}

/// A constant is kept from a write by its tag and by its row: one of the value's own row, of the constructor a test finds there, may be the value, and one of another row is no value read as this one.
#[test]
fn a_constant_of_another_row_keeps_no_write_off() {
    for (own, rows) in [(false, vec!["n into x"]), (true, vec![])] {
        let mut m = Forged::new();
        let constant = match own {
            true => m.row_of("constant", [nat(A), NONE, NONE, nat(0)]),
            false => m.constant_of_another_row("constant"),
        };
        m.tuple("beside", vec![constant]);
        let t = m.a("t", NONE, NONE, 1);
        let holder = m.tuple("holder", vec![t]);
        let x = m.op("x", Intrinsic::TupleGet(0), vec![holder]);
        m.is(
            &x,
            A,
            |m| {
                let n = m.a("n", NONE, NONE, 2);
                m.end_reading(&n);
            },
            |m| {
                let number = m.number(3);
                m.end(halt(vec![number]));
            },
        );
        assert_eq!(m.found(), rows, "a constant of its own row: {own}");
    }
}

/// An update of a list some constant may be stays a `ListSet`, and says that a constant is why.
#[test]
fn a_list_a_constant_may_be_is_not_overwritten_and_says_why() {
    for (constant, given_up) in [(true, vec![Reason::Constant]), (false, vec![])] {
        let mut m = Forged::new();
        let first = if constant { nat(1) } else { m.number(1) };
        let l = m.list("l", vec![first]);
        let set = m.set("set", &l, nat(0), nat(2));
        let last = m.element("last", &set, nat(0));
        m.end(halt(vec![last]));
        assert_eq!(m.given_up(), given_up, "a list of literals: {constant}");
    }
}

/// A function that reads a slot by a call alone is judged again where that slot turns out shared, as one that reads the row itself is.
#[test]
fn a_caller_of_what_reads_a_slot_is_judged_again_with_it() {
    for (reads, held_twice) in [(false, true), (true, true), (false, false)] {
        let mut m = Forged::new();
        let get = m.function("get", ["p"], |m, _, [p]| {
            let read = m.slot("read", &p, 0);
            m.hand_back(read);
        });
        let make = m.function("make", [], |m, _, []| {
            let (one, two) = (m.number(1), m.number(2));
            let (x, y) = (m.list("x", vec![one]), m.list("y", vec![two]));
            let a = m.a("a", x.clone(), NONE, 3);
            let b = m.a("b", if held_twice { x } else { y }, NONE, 4);
            let both = m.list("both", vec![a, b]);
            m.hand_back(both);
        });
        let both = m.call("both", make, vec![]);
        let first = m.element("first", &both, nat(0));
        let c = m.call("c", get, vec![first.clone()]);
        let set = m.set("set", &c, nat(0), nat(9));
        let second = m.element("second", &both, nat(1));
        let d = m.call("d", get, vec![second]);
        let mut last = vec![
            m.element("written", &set, nat(0)),
            m.element("left", &d, nat(0)),
        ];
        if reads {
            last.push(m.number_of(&first));
        }
        m.end(halt(last));
        assert_eq!(
            m.standing(),
            usize::from(!held_twice),
            "{reads} {held_twice}"
        );
    }
}

/// A closure's caller may hold what it hands the closure, and nothing follows what it does.
#[test]
fn a_function_that_escapes_writes_into_none_of_its_parameters() {
    for (escapes, rows) in [(false, vec!["n into p"]), (true, vec![])] {
        let mut m = Forged::new();
        let f = m.function("f", ["p"], |m, _, [p]| {
            m.is(
                &p,
                A,
                |m| {
                    let n = m.a("n", NONE, NONE, 2);
                    m.hand_back(n);
                },
                |m| m.hand_back(p.clone()),
            );
        });
        if escapes {
            m.boxed(Atom::Fun(f));
        }
        let t = m.a("t", NONE, NONE, 1);
        let answer = m.call("answer", f, vec![t]);
        m.end_reading(&answer);
        assert_eq!(m.found(), rows, "it escapes: {escapes}");
    }
}
