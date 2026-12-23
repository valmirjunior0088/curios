use {super::*, curios_algebra::Deduction};

/// The shape [`FUSION_CAP`] makes reachable: a left-nested concatenation as deep as an accumulation loop is long, since an accumulator past the cap keeps one node per step instead of fusing into one run.
fn deep_bytes(depth: usize) -> Term {
    let leaf = |byte| {
        Term::from(Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(
            vec![byte],
        ))))
    };

    (0..depth).fold(leaf(0x30), |acc, _| {
        Subterm::Intrinsic(Intrinsic::BytesConcat {
            operands: vec![acc, leaf(0x31)],
        })
        .into()
    })
}

/// Its `List` twin, over an element type that stays symbolic.
fn deep_list(depth: usize) -> Term {
    let elem = Term::free_var(&crate::Free::local(0, Some("T")));
    let leaf = |index: u64| {
        Term::from(Subterm::Intrinsic(Intrinsic::List {
            element: elem.clone(),
            items: vec![Term::free_var(&crate::Free::local(index, Some("e")))].into(),
        }))
    };

    (0..depth).fold(leaf(1), |acc, _| {
        Subterm::Intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: vec![acc, leaf(2)],
        })
        .into()
    })
}

// A hundred thousand levels is what a loop builds: `FUSION_CAP` leaves a concatenation past it standing rather than fusing it into one run, so the walks here see depth — and a walk that recursed once per level would spend one granted segment and then the process, were it not checked at each level. The same depth constant for the same reason as `curios-surface`'s `spelling::form_tests::a_deep_term_is_printed_without_overflowing` and `term::tests::sharing::deep_terms_compare_without_native_recursion`.
#[test]
fn a_deep_concatenation_peels_its_first_generator() {
    const DEEP: usize = 100_000;

    let (head, _tail) = peel_first_atom(&deep_bytes(DEEP))
        .expect("a literal-led concatenation exposes its leading byte");

    assert_eq!(
        head,
        Term::from(Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(
            vec![0x30]
        )))),
        "the leftmost leaf's byte, found under a hundred thousand levels"
    );
}

#[test]
fn a_deep_list_concatenation_peels_its_first_element() {
    const DEEP: usize = 100_000;

    let (head, _tail) =
        peel_first_elem(&deep_list(DEEP)).expect("a literal-led concatenation exposes its head");

    assert_eq!(
        head,
        Term::free_var(&crate::Free::local(1, Some("e"))),
        "the leftmost leaf's element"
    );
}

// The conversion side of the same depth: [`fronts`] reads both values a stretch at a time through the levels of each, a different walk than one generator's, so it needs its own evidence. Comparing a value against itself is the cheapest thing that forces both sides through it.
#[test]
fn a_deep_concatenation_is_read_for_conversion() {
    const DEEP: usize = 100_000;

    let bytes = deep_bytes(DEEP);
    let Subterm::Intrinsic(intrinsic) = &*bytes else {
        unreachable!("a concatenation");
    };

    assert!(
        matches!(
            crate::spine::peel_sequence(intrinsic, intrinsic),
            Some(Deduction::Equal)
        ),
        "a value is itself, however deeply it is nested"
    );

    let list = deep_list(DEEP);
    let Subterm::Intrinsic(intrinsic) = &*list else {
        unreachable!("a concatenation");
    };

    assert!(
        matches!(
            crate::spine::peel_sequence(intrinsic, intrinsic),
            Some(Deduction::Equal)
        ),
        "the `List` twin"
    );
}

// Every pair of a hundred and fifty-six values, each built of the same few parts at up to three levels, so most of what two of them share they reach by several paths and grouped apart: two closed byte strings are one exactly where their bytes are, and otherwise apart.
#[test]
fn two_values_are_one_where_their_bytes_are_however_their_parts_are_shared() {
    let runs = [&[0u8][..], &[0, 0], &[0, 1]].map(|bytes| {
        (
            Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(bytes.to_vec()))),
            bytes.to_vec(),
        )
    });
    let joined = |parts: &[(Term, Vec<u8>)]| {
        let mut values = Vec::new();
        for (this, these) in parts {
            for (that, those) in parts {
                values.push((
                    Term::intrinsic(Intrinsic::bytes_concat([this.clone(), that.clone()])),
                    [these.as_slice(), those].concat(),
                ));
            }
        }
        values
    };
    let mut values = runs.to_vec();
    values.extend(joined(&runs));
    values.extend(joined(&values));

    for (this, these) in &values {
        for (that, those) in &values {
            let read = fronts(&Sequence::Bytes, this, that, false);

            assert!(
                match these == those {
                    true => matches!(read, Fronts::Equal),
                    false => matches!(read, Fronts::Apart),
                },
                "{these:?} against {those:?}"
            );
        }
    }
}

// A part both sides hold is passed over only where every generator of it would be read, and what follows is handed back as a walk of the part would leave it: past closed bytes in either reading, past a symbolic byte only where symbols are read, and never past an operand no generator is read off.
#[test]
fn a_shared_part_is_passed_over_only_where_it_is_read_whole() {
    let run = |byte| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![byte])));
    let named = |index, name| Term::free_var(&crate::Free::local(index, Some(name)));
    let symbol = Term::intrinsic(Intrinsic::bytes_append(
        Term::intrinsic(Intrinsic::Bytes(Binary::empty())),
        named(0, "s"),
    ));
    let (y, z) = (named(1, "y"), named(2, "z"));
    let joined = |parts: [&Term; 2]| {
        Term::intrinsic(Intrinsic::BytesConcat {
            operands: parts.map(Term::clone).to_vec(),
        })
    };
    let rest = |shared: &dyn Fn() -> Term, ends: [&Term; 2], symbols| {
        let [left, right] = ends.map(|end| joined([&shared(), end]));
        match fronts(&Sequence::Bytes, &left, &right, symbols) {
            Fronts::Rest(left, right) => Some((left, right)),
            _ => None,
        }
    };

    let closed = || joined([&run(1), &run(1)]);
    let symbolic = || joined([&run(1), &symbol]);
    let standing = || joined([&run(1), &y]);
    let follows = Some((y.clone(), z.clone()));

    assert_eq!(rest(&closed, [&y, &z], false), follows);
    assert_eq!(rest(&closed, [&y, &z], true), follows);
    assert_eq!(rest(&symbolic, [&y, &z], true), follows);
    assert_eq!(
        rest(&symbolic, [&y, &z], false),
        Some((joined([&symbol, &y]), joined([&symbol, &z])))
    );
    assert_eq!(
        rest(&standing, [&run(1), &run(2)], true),
        Some((joined([&y, &run(1)]), joined([&y, &run(2)])))
    );
}

// Two values built apart, each a hundred levels or two hundred over one standing operand and apart at the end: twice the depth is twice the looks, since a part of no known length is entered and never compared.
#[test]
fn twins_over_a_standing_operand_are_read_in_their_depth() {
    let looked = |depth: usize| {
        let value = |last| {
            let run = |byte| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![byte])));
            let first = Term::free_var(&crate::Free::local(0, Some("y")));
            let value = (0..depth).fold(first, |below, _| {
                Term::intrinsic(Intrinsic::BytesConcat {
                    operands: vec![below, run(1)],
                })
            });
            Term::intrinsic(Intrinsic::BytesConcat {
                operands: vec![value, run(last)],
            })
        };
        let (left, right) = (value(1), value(2));
        let _ = (left.structural_hash(), right.structural_hash());
        let before = crate::looks();
        assert!(matches!(
            fronts(&Sequence::Bytes, &left, &right, true),
            Fronts::Operands { .. }
        ));
        crate::looks() - before
    };

    let (once, twice) = (looked(100), looked(200));
    assert!(twice < 3 * once, "{once} looks, then {twice}");
}
