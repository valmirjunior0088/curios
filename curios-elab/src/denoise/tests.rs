use {
    curios_common::{Plicity, Qualifier},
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

/// A redex stands where contracting it would put a part that holds a `match` in two places, an argument or a part of the value a `match` is on; one that puts it in one place, or copies a part that holds none, is contracted, and so is a lambda that takes a `use`, whatever it copies. At the head of a side, one that stands is contracted as well.
#[test]
fn a_redex_that_would_copy_a_match_stands() {
    type Redex<'a> = &'a dyn Fn(Term, Term) -> Term;

    let [v, n, b, t, w] = [(0, "v"), (1, "n"), (2, "b"), (3, "t"), (4, "w")]
        .map(|(id, name)| Free::local(id, Some(name)));
    let nat = || Term::intrinsic(Intrinsic::NatType);
    let call = |arguments: Vec<Term>| Term::apply(Term::free_var(&v), arguments);
    let family = Global::Authored(Qualifier::from(["Box"]));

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
    let family = Global::Authored(Qualifier::from(["Box"]));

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
