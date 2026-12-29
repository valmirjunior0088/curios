use {
    curios_common::{Authored, Plicity},
    curios_core::{Build, Free, Global, Intrinsic, Nat, Term, looks, test_support::BuildMatch},
};

/// A binder no term of these tests names.
fn part() -> Free {
    Free::local(1_000, None)
}

/// A lambda applied where it stands is contracted for display, under a binder as at the root, and a lambda no argument reaches is left: `(c) => ((a, b) => a + b)(c, 1)` is shown as `(c) => c + 1`.
#[test]
fn an_applied_lambda_is_contracted_where_it_stands() {
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let a = Free::local(0, Some("a"));
    let b = Free::local(1, Some("b"));
    let c = Free::local(2, Some("c"));
    let one = Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)));

    let sum = Term::func(
        [(a, nat()), (b, nat())],
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&a), Term::free_var(&b))),
    );
    let applied = Term::func(
        [(c, nat())],
        Term::apply(sum, [Term::free_var(&c), one.clone()]),
    );
    let shown = Term::func(
        [(c, nat())],
        Term::intrinsic(Intrinsic::nat_add(Term::free_var(&c), one)),
    );

    assert_eq!(super::contract_redexes(&applied, part()), shown);
}

/// A line that only states the type of the value it is, as what elaboration writes ends in, is shown as its value, and one whose value is read by more than its own name stands.
#[test]
fn a_line_that_is_its_value_is_shown_as_it() {
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let [a, answer] = [("a", 0), ("answer", 1)].map(|(name, index)| Free::local(index, Some(name)));
    let stated = |tail: Term| Term::let_block(vec![(answer, nat(), Term::free_var(&a))], tail);
    let read = stated(Term::intrinsic(Intrinsic::nat_add(
        Term::free_var(&answer),
        Term::intrinsic(Intrinsic::Nat(Nat::new(1usize))),
    )));

    assert_eq!(
        super::contract_redexes(&stated(Term::free_var(&answer)), part()),
        Term::free_var(&a)
    );
    assert_eq!(super::contract_redexes(&read, part()), read);
}

/// A redex stands where contracting it would put a part that holds a `match` in two places, an argument or a part of the value a `match` is on; one that puts it in one place, or copies a part that holds none, is contracted, and so is a lambda that takes a `use`, whatever it copies. At the head of a side, one that stands is contracted as well.
#[test]
fn a_redex_that_would_copy_a_match_stands() {
    type Redex<'a> = &'a dyn Fn(Term, Term) -> Term;

    let [v, n, b, t, w] = [(0, "v"), (1, "n"), (2, "b"), (3, "t"), (4, "w")]
        .map(|(id, name)| Free::local(id, Some(name)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let call = |arguments: Vec<Term>| Term::apply(Term::free_var(&v), arguments);
    let family = Global::Authored(Authored::from(["Box"]));

    let applied = |body: Term, handed: Term| Term::apply(Term::func([(t, nat())], body), [handed]);
    let under_a_use = |body: Term, handed: Term| {
        let function = Term::func_marked(
            [(Plicity::Explicit, t, nat()), (Plicity::Witness, w, nat())],
            body,
        );
        Term::apply_marked(
            function,
            [
                (Plicity::Explicit, handed),
                (Plicity::Witness, Term::free_var(&n)),
            ],
        )
    };
    let unboxed = |body: Term, handed: Term| {
        Term::induct_match(
            family,
            Term::variant(family, Vec::<Term>::new(), "box", [handed]),
            nat(),
            [("box", vec![t], body)],
        )
    };

    let choice = Term::bool_match(
        Term::free_var(&b),
        nat(),
        Term::free_var(&n),
        Term::free_var(&n),
    );
    let plain = call(vec![Term::free_var(&n)]);
    let rows: [(&str, Redex<'_>, usize, &Term, bool); 7] = [
        ("a choice at two uses", &applied, 2, &choice, true),
        ("a choice at one use", &applied, 1, &choice, false),
        ("a call at two uses", &applied, 2, &plain, false),
        ("a choice beside a `use`", &under_a_use, 2, &choice, false),
        ("a choice in a payload at two", &unboxed, 2, &choice, true),
        ("a choice in a payload at one", &unboxed, 1, &choice, false),
        ("a call in a payload at two", &unboxed, 2, &plain, false),
    ];
    for (shape, redex, uses, handed, stands) in rows {
        let term = redex(call(vec![Term::free_var(&t); uses]), handed.clone());
        let reduct = call(vec![handed.clone(); uses]);
        let contracted = super::contract_redexes(&term, part());

        match stands {
            true => assert_eq!(contracted, term, "{shape}"),
            false => assert_eq!(contracted, reduct, "{shape}"),
        }
        assert_eq!(
            super::Contractions::over(part()).at_head(&contracted),
            reduct,
            "{shape}"
        );
    }
}

/// A match whose arm goes on to match what its scrutinee waits on is shown as that arm, however many such stand above it: what a step takes from an equation is ahead of a match its author wrote, and says nothing that match does not. It stands where the arm matches something else or names what it takes, and where the scrutinee may wait on another call.
#[test]
fn a_match_its_own_arm_repeats_is_shown_once() {
    let [h, k, n, z, w] = [(0, "h"), (1, "k"), (2, "n"), (3, "z"), (4, "w")]
        .map(|(id, name)| Free::local(id, Some(name)));
    let family = Global::Authored(Authored::from(["Eq"]));
    let taking = |binder: Free, head: Term, body: Term| {
        Term::induct_match(
            family,
            head,
            Term::intrinsic(Intrinsic::NatType),
            [("refl", vec![binder], body)],
        )
    };
    let on = |head: Term, body: Term| taking(z, head, body);
    let [h, k, n, taken] = [h, k, n, w].map(|name| Term::free_var(&name));
    let refl = Term::variant(family, Vec::<Term>::new(), "refl", [n.clone()]);
    let written = on(h.clone(), n.clone());
    let part = |of: &Term| on(of.clone(), refl.clone());

    for ahead in [part(&h), part(&part(&h))] {
        let stepped = on(ahead.clone(), written.clone());

        assert_eq!(super::contract_redexes(&stepped, self::part()), written);
        assert_eq!(
            super::contract_redexes(&on(ahead, stepped), self::part()),
            written
        );
    }
    for stands in [
        on(part(&k), written.clone()),
        taking(w, part(&h), on(h.clone(), taken)),
        on(on(h.clone(), Term::apply(k, [n.clone()])), written.clone()),
    ] {
        assert_eq!(
            super::contract_redexes(&stands, self::part()),
            stands,
            "{stands:?}"
        );
    }
}

/// A line that nobody named is shown where the one place that reads it does, as elaboration names a value that several steps read. One its author named stands, and so does one two places read.
#[test]
fn a_line_nobody_named_is_shown_where_it_is_read() {
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let f = Term::free_var(&Free::local(0, Some("f")));
    let value = Term::apply(
        f.clone(),
        [Term::intrinsic(Intrinsic::Nat(Nat::new(1usize)))],
    );
    let line = |name: Option<&str>, uses: usize| {
        let binder = Free::local(1, name);
        let read = Term::apply(f.clone(), vec![Term::free_var(&binder); uses]);

        Term::let_block(vec![(binder, nat(), value.clone())], read)
    };

    assert_eq!(
        super::contract_redexes(&line(None, 1), part()),
        Term::apply(f.clone(), [value.clone()])
    );
    for stands in [line(Some("n"), 1), line(None, 2)] {
        assert_eq!(super::contract_redexes(&stands, part()), stands);
    }
}

/// Such a line stands where its value would be put in an arm of a match on what it holds: in the arm of a match on `e`, `e` is the case, and says no more what it said outside. In an arm of a match on another value it is shown there.
#[test]
fn a_line_read_in_an_arm_that_takes_its_value_stands() {
    let [f, e, k] = [(0, "f"), (1, "e"), (2, "k")]
        .map(|(id, name)| Term::free_var(&Free::local(id, Some(name))));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let read_on = |head: &Term, value: &Term| {
        let line = Free::local(3, None::<&str>);
        let read = Term::apply(f.clone(), [Term::free_var(&line)]);
        let shown = Term::apply(f.clone(), [value.clone()]);
        let on = |body: Term| Term::bool_match(head.clone(), nat(), body, nat());

        (
            Term::let_block(vec![(line, nat(), value.clone())], on(read)),
            on(shown),
        )
    };
    let held = Term::apply(f.clone(), [e.clone()]);

    for value in [&e, &held] {
        let (stands, _) = read_on(&e, value);
        assert_eq!(super::contract_redexes(&stands, part()), stands);
        let (line, shown) = read_on(&k, value);
        assert_eq!(super::contract_redexes(&line, part()), shown);
    }
}

/// A contraction costs the graph it is handed: twice the levels are under three times the looks, however often a level names the one below. A second contraction finds nothing left to contract.
#[test]
fn a_contraction_costs_the_graph_it_is_handed() {
    type Level<'a> = &'a dyn Fn(Term) -> Term;

    let [v, n, t, x, a, b] = [(0, "v"), (1, "n"), (2, "t"), (3, "x"), (4, "a"), (5, "b")]
        .map(|(id, name)| Free::local(id, Some(name)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let call = |arguments: Vec<Term>| Term::apply(Term::free_var(&v), arguments);
    let held = || Term::func([(x, nat())], Term::free_var(&t));
    let twice = || call(vec![held(), held()]);
    let family = Global::Authored(Authored::from(["Box"]));

    let applied = |below: Term| Term::apply(Term::func([(t, nat())], twice()), [below]);
    let chosen = |below: Term| {
        let either = Term::bool_match(
            Term::free_var(&v),
            nat(),
            Term::free_var(&t),
            Term::free_var(&t),
        );
        Term::apply(Term::func([(t, nat())], either), [below])
    };
    let under_a_call = |below: Term| applied(call(vec![below]));
    let curried = |below: Term| {
        let zero = Term::intrinsic(Intrinsic::Nat(Nat::new(0usize)));
        Term::apply(call(vec![below]), [zero])
    };
    let payload = |below: Term| {
        Term::induct_match(
            family,
            Term::variant(family, Vec::<Term>::new(), "box", [below]),
            nat(),
            [("box", vec![t], twice())],
        )
    };
    let handed_twice = |below: Term| {
        let both = call(vec![Term::free_var(&a), Term::free_var(&b)]);
        Term::apply(
            Term::func([(a, nat()), (b, nat())], both),
            [below.clone(), below],
        )
    };

    let rows: [(&str, Level<'_>, bool); 6] = [
        ("a redex in a redex's argument", &applied, true),
        ("a redex that stands over one that does", &chosen, true),
        ("a redex in a call a redex is handed", &under_a_call, true),
        ("a call in the head of a call", &curried, false),
        ("a redex in a constructor's payload", &payload, true),
        ("one node handed to a redex twice", &handed_twice, true),
    ];
    for (shape, level, holds_a_redex) in rows {
        let looked = |depth: usize| {
            let term = (0..depth).fold(Term::free_var(&n), |below, _| level(below));
            let before = looks();
            let contracted = super::contract_redexes(&term, part());
            let looked = looks() - before;
            assert_eq!(contracted != term, holds_a_redex, "{shape}");
            assert_eq!(
                super::contract_redexes(&contracted, part()),
                contracted,
                "{shape}"
            );

            looked
        };
        let (shallow, deep) = (looked(8), looked(16));

        assert!(
            deep < 3 * shallow,
            "{shape}: {shallow} looks at eight levels and {deep} at sixteen"
        );
    }
}
