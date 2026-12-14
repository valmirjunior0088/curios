//! Lengths, windows, indices and equality over a spine, which may not depend on how its run is grouped.

use {
    crate::reduce::intrinsic::{reduce_intrinsic, test_support::*},
    crate::{test_support::*, *},
    curios_num::Binary,
};

// Regression: `get(append(0x[], b), 0)` must reduce to `b` through its own base-case arm — the cons peel's symbolic head chunk IS `append(0x[], b)`, so without that arm the rewrite would rebuild the redex it came from until the step budget exhausted.
#[test]
fn a_get_of_a_symbolic_cons_head_is_the_head() {
    let byte = Term::free_var(&Free::local(0, Some("b")));
    let empty: Term = Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())).into();
    let cons = Term::intrinsic(Intrinsic::bytes_append(empty, byte.clone()));
    let zero = Term::intrinsic(Intrinsic::Nat(Nat::Zero));
    let get = Intrinsic::bytes_get(cons, zero, qed());

    let reduced = reduce_intrinsic(&mut Inert, &get).expect("reduces");

    assert_eq!(Term::from(reduced), byte);
}

/// **What `Bytes/length` answers from has to agree with what the run actually is.** A length is a definitional equation, so a measure that disagreed with the run would be a false one, and congruence carries a false equation to `False`. Ground truth here is the fused literal's own byte count, so this pins the measure to the representation rather than to itself — and it varies the grouping, including the left-nested shape an accumulation builds, because grouping is exactly what the measure must not be able to see.
#[test]
fn a_length_does_not_depend_on_how_its_run_is_grouped() {
    let whole: &[u8] = &[0x30, 0x31, 0x32, 0x33, 0x34];

    for spelling in groupings(whole) {
        let length = reduce_intrinsic(&mut Folding, &Intrinsic::BytesLen(spelling))
            .expect("a length over a literal run reduces");

        assert_eq!(
            length,
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(whole.len()))),
            "every grouping of the same run is the same length",
        );
    }
}

/// The control the test above would be worthless without: an operand the measure cannot read must leave the length stuck over it rather than be silently skipped. Skipping one is the sharp failure — it would report `2` for a value at least two bytes long, which is a false equation in the admitting direction.
#[test]
fn an_unmeasurable_operand_is_not_skipped() {
    let spine = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![run_bytes(&[0x30, 0x31]), symbol(0, "b")],
    });

    let length = reduce_intrinsic(&mut Folding, &Intrinsic::BytesLen(spine))
        .expect("a length over a symbolic tail reduces to a neutral sum");

    assert_ne!(
        length,
        Subterm::Intrinsic(Intrinsic::Nat(Nat::new(2usize))),
        "the literal prefix is not the whole length",
    );
}

/// **A window located by operand lengths has to be the window.** `Bytes/slice` reaches its result by measuring the operands and narrowing the two at the edges, rather than peeling one byte at a time; the two must agree for every grouping, or slicing would depend on how a value was spelled.
#[test]
fn a_window_over_a_spine_is_the_window_over_its_run() {
    let whole: &[u8] = &[0x30, 0x31, 0x32, 0x33, 0x34];

    for spelling in groupings(whole) {
        for (start, count) in [(0usize, 5usize), (0, 2), (1, 3), (2, 3), (3, 0), (4, 1)] {
            let window = Intrinsic::bytes_slice(
                spelling.clone(),
                lit(start as u32),
                lit(count as u32),
                qed(),
            );

            let sliced = reduce_intrinsic(&mut Folding, &window).expect("a window reduces");

            assert_eq!(
                sliced,
                Subterm::Intrinsic(Intrinsic::Bytes(Binary::from_bytes(
                    whole[start..start + count].to_vec()
                ),)),
                "the {count} bytes at {start} are the same however the run is grouped",
            );
        }
    }
}

/// The index twin of the window test: reading a byte must not depend on the grouping either.
#[test]
fn an_index_into_a_spine_reads_the_same_byte() {
    let whole: &[u8] = &[0x30, 0x31, 0x32, 0x33, 0x34];

    for spelling in groupings(whole) {
        for (index, expected) in whole.iter().enumerate() {
            let read = Intrinsic::bytes_get(spelling.clone(), lit(index as u32), qed());
            let byte = reduce_intrinsic(&mut Folding, &read).expect("an index reduces");

            assert_eq!(
                byte,
                Subterm::Intrinsic(Intrinsic::Byte(*expected)),
                "index {index} is the same byte however the run is grouped",
            );
        }
    }
}

/// **A window across operands too large to fuse is located across them.** Below [`FUSION_CAP`] a spine of literals fuses into one run before any window reads it, so only runs past the cap reach the window located over several operands: it takes an operand it covers whole as it stands, narrows the two at its edges, and keeps the concatenation, since the covered operand is itself past the cap.
#[test]
fn a_window_across_runs_past_the_fusion_cap_is_the_window_over_their_bytes() {
    let length = FUSION_CAP + 6;
    let runs = (0..3u8)
        .map(|run| {
            (0..length)
                .map(|index| run.wrapping_mul(100).wrapping_add(index as u8))
                .collect::<Vec<u8>>()
        })
        .collect::<Vec<_>>();
    let bytes =
        |values: &[u8]| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(values.to_vec())));
    let operands = runs.iter().map(|run| bytes(run)).collect::<Vec<_>>();
    let spine = Term::intrinsic(Intrinsic::BytesConcat {
        operands: operands.clone(),
    });

    let (start, count) = (length - 10, length + 20);
    let window = Intrinsic::bytes_slice(spine, lit(start as u32), lit(count as u32), qed());
    let sliced = reduce_intrinsic(&mut Folding, &window).expect("a window reduces");

    assert_eq!(
        sliced,
        Subterm::Intrinsic(Intrinsic::BytesConcat {
            operands: vec![
                bytes(&runs[0][start..]),
                operands[1].clone(),
                bytes(&runs[2][..10]),
            ],
        }),
        "the ten bytes before the seam, the middle run whole, and the ten after",
    );
}

/// **A pointwise operation over runs too large to fuse is the operation over their bytes.** [`FUSION_CAP`] leaves a concatenation of such runs standing, and it is the same closed value as the run it would have fused to, so the fold reads it as that run whether the other operand is one literal or a concatenation grouped otherwise; one holding a symbolic run keeps its node.
#[test]
fn a_pointwise_operation_over_runs_past_the_fusion_cap_is_the_operation_over_their_bytes() {
    let length = FUSION_CAP + 6;
    let left = (0..2 * length)
        .map(|index| index as u8)
        .collect::<Vec<u8>>();
    let right = (0..2 * length)
        .map(|index| (index as u8).wrapping_mul(7))
        .collect::<Vec<u8>>();
    let spine = |values: &[u8], at: usize| {
        Term::intrinsic(Intrinsic::BytesConcat {
            operands: vec![run_bytes(&values[..at]), run_bytes(&values[at..])],
        })
    };
    let xor = left
        .iter()
        .zip(&right)
        .map(|(left, right)| left ^ right)
        .collect::<Vec<u8>>();

    for (spelled, other) in [
        (spine(&left, length), run_bytes(&right)),
        (spine(&left, length), spine(&right, length + 1)),
    ] {
        let combined = reduce_intrinsic(&mut Folding, &Intrinsic::bytes_xor(spelled, other, qed()))
            .expect("a pointwise operation reduces");

        assert_eq!(
            Term::from(combined),
            run_bytes(&xor),
            "the operation over the runs' bytes, however each operand is grouped",
        );
    }

    let symbolic = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![run_bytes(&left[..length]), symbol(1, "tail")],
    });
    let kept = reduce_intrinsic(
        &mut Folding,
        &Intrinsic::bytes_xor(symbolic.clone(), run_bytes(&right), qed()),
    )
    .expect("a pointwise operation reduces");

    assert_eq!(
        kept,
        Subterm::Intrinsic(Intrinsic::bytes_xor(symbolic, run_bytes(&right), qed())),
        "a symbolic run leaves nothing to combine",
    );
}

#[test]
fn a_list_length_window_and_index_do_not_depend_on_grouping() {
    let whole: &[u32] = &[1, 2, 3, 4, 5];
    let elem = symbol(1000, "T");
    let concat = |parts: Vec<Term>| {
        Term::intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: parts,
        })
    };

    let groupings = [
        list_of(whole),
        concat(vec![list_of(&whole[..2]), list_of(&whole[2..])]),
        concat(vec![
            concat(vec![list_of(&whole[..1]), list_of(&whole[1..2])]),
            list_of(&whole[2..]),
        ]),
    ];

    for spelling in groupings {
        let length = reduce_intrinsic(
            &mut Folding,
            &Intrinsic::ListLen {
                element: elem.clone(),
                list: spelling.clone(),
            },
        )
        .expect("a length over an element run reduces");

        assert_eq!(
            length,
            Subterm::Intrinsic(Intrinsic::Nat(Nat::new(whole.len()))),
            "every grouping of the same run is the same length",
        );

        for (start, count) in [(0usize, 5usize), (1, 3), (2, 3), (3, 0)] {
            let window = Intrinsic::list_slice(
                elem.clone(),
                spelling.clone(),
                lit(start as u32),
                lit(count as u32),
                qed(),
            );
            let sliced = reduce_intrinsic(&mut Folding, &window).expect("a window reduces");

            assert_eq!(
                sliced,
                Term::unwrap_or_clone(list_of(&whole[start..start + count])),
                "the {count} elements at {start} are the same however the run is grouped",
            );
        }

        for (index, expected) in whole.iter().enumerate() {
            let read =
                Intrinsic::list_get(elem.clone(), spelling.clone(), lit(index as u32), qed());
            let element = reduce_intrinsic(&mut Folding, &read).expect("an index reduces");

            assert_eq!(
                element,
                Term::unwrap_or_clone(symbol(*expected, "e")),
                "index {index} is the same element however the run is grouped",
            );
        }
    }
}

/// **The reducer computes, and states no law.** Each term here is equal to a simpler one by a lemma `/std` proves by induction, and none is a step of its operation's definition, which reads only the generators a value opens with. So over a value that opens with none, a length, a window, an update, a map and an equality stay the operation they are, whatever the laws say of them.
#[test]
fn an_operation_over_a_value_that_opens_with_no_generator_is_stuck() {
    let elem = symbol(1000, "T");
    let (bs, cs, k) = (sym(0, "bs"), sym(1, "cs"), sym(2, "k"));
    let (xs, index, written) = (symbol(3, "xs"), symbol(4, "i"), symbol(77, "x"));
    let binder = Free::local(5, Some("v"));
    let joined = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![bs.clone(), cs.clone()],
    });
    let measure = |bytes: &Term| Term::intrinsic(Intrinsic::bytes_len(bytes.clone()));
    let updated = Term::intrinsic(Intrinsic::list_set(
        elem.clone(),
        xs.clone(),
        index,
        written,
        qed(),
    ));

    let length = fold(measure(&joined));
    assert!(
        matches!(&*length, Subterm::Intrinsic(Intrinsic::BytesLen(..))),
        "`length(0x[..bs, ..cs])` is no sum: {length:?}"
    );

    let window = fold(Term::intrinsic(Intrinsic::bytes_slice(
        joined.clone(),
        measure(&bs),
        measure(&cs),
        qed(),
    )));
    assert!(
        matches!(&*window, Subterm::Intrinsic(Intrinsic::BytesSlice { .. })),
        "the window from the seam of `0x[..bs, ..cs]` to its end is not `cs`: {window:?}"
    );

    let kept = fold(Term::intrinsic(Intrinsic::ListLen {
        element: elem.clone(),
        list: updated,
    }));
    assert!(
        matches!(
            &*kept,
            Subterm::Intrinsic(Intrinsic::ListLen { list, .. })
                if matches!(&**list, Subterm::Intrinsic(Intrinsic::ListSet { .. }))
        ),
        "`length(set(xs, i, x))` is not `length(xs)`: {kept:?}"
    );

    let mapped = fold(Term::intrinsic(Intrinsic::list_map(
        elem.clone(),
        elem.clone(),
        xs,
        Term::func([(binder, elem)], Term::free_var(&binder)),
    )));
    assert!(
        matches!(&*mapped, Subterm::Intrinsic(Intrinsic::ListMap { .. })),
        "a map by the identity is not its list: {mapped:?}"
    );

    let appended = Term::intrinsic(Intrinsic::bytes_append(bs.clone(), k));
    let longer = fold(Term::intrinsic(Intrinsic::bytes_eql(appended, bs.clone())));
    assert!(
        matches!(&*longer, Subterm::Intrinsic(Intrinsic::BytesEql(..))),
        "`append(bs, k) == bs` is not decided by the lengths: {longer:?}"
    );

    let extended = fold(Term::intrinsic(Intrinsic::bytes_eql(joined, bs)));
    assert!(
        matches!(&*extended, Subterm::Intrinsic(Intrinsic::BytesEql(..))),
        "`0x[..bs, ..cs] == bs` is undecided: {extended:?}"
    );
}

/// `0x[h, ..t]` as lowering spells a cons: `h` appended to no bytes, then the rest.
fn cons(head: Term, tail: Term) -> Term {
    let empty: Term = Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())).into();
    Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![Term::intrinsic(Intrinsic::bytes_append(empty, head)), tail],
    })
}

/// Equality is read past the literal bytes two runs share, as `Nat`'s comparisons are read past their common floor: what is left holds exactly when the pair does. A symbolic byte opening both is compared, as any two symbolic bytes are (`two_runs_opening_with_a_byte_are_equal_when_the_bytes_and_the_rest_are`): that a byte equals itself is a fact no fold decides.
#[test]
fn a_common_prefix_leaves_the_equality_of_what_follows_it() {
    let (a, b, h) = (sym(0, "a"), sym(1, "b"), sym(2, "h"));
    let past = Intrinsic::bytes_eql(a.clone(), b.clone());

    let literal = |tail: Term| {
        Term::intrinsic(Intrinsic::BytesConcat {
            operands: vec![run_bytes(&[1]), tail],
        })
    };
    let folded = fold(Term::intrinsic(Intrinsic::bytes_eql(
        literal(a.clone()),
        literal(b.clone()),
    )));
    assert_eq!(
        folded,
        Term::intrinsic(past.clone()),
        "`0x[1, ..a] == 0x[1, ..b]` is `a == b`"
    );

    let folded = fold(Term::intrinsic(Intrinsic::bytes_eql(
        cons(h.clone(), a),
        cons(h.clone(), b),
    )));
    let byte = || Term::intrinsic(Intrinsic::ByteToNat(h.clone()));
    assert_eq!(
        folded,
        Term::intrinsic(Intrinsic::BoolAnd(
            Term::intrinsic(Intrinsic::nat_eql(byte(), byte())),
            Term::intrinsic(past),
        )),
        "`0x[h, ..a] == 0x[h, ..b]` is `h == h && a == b`"
    );
}

/// Two runs that each open with a byte the peel cannot read are equal exactly when the bytes are and the rest are, the bytes compared as `/std/Byte`'s `==` compares them: the free monoid cancels, and a byte is one generator.
#[test]
fn two_runs_opening_with_a_byte_are_equal_when_the_bytes_and_the_rest_are() {
    let (a, b, h, k) = (sym(0, "a"), sym(1, "b"), sym(2, "h"), sym(3, "k"));

    let folded = fold(Term::intrinsic(Intrinsic::bytes_eql(
        cons(h.clone(), a.clone()),
        cons(k.clone(), b.clone()),
    )));
    let expected = Term::intrinsic(Intrinsic::BoolAnd(
        Term::intrinsic(Intrinsic::nat_eql(to_nat_of(h), to_nat_of(k.clone()))),
        Term::intrinsic(Intrinsic::bytes_eql(a.clone(), b.clone())),
    ));
    assert_eq!(
        folded, expected,
        "`0x[h, ..a] == 0x[k, ..b]` is `h == k && a == b`"
    );

    let opened = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![run_bytes(&[2, 3]), a.clone()],
    });
    let folded = fold(Term::intrinsic(Intrinsic::bytes_eql(
        opened,
        cons(k.clone(), b.clone()),
    )));
    let expected = Term::intrinsic(Intrinsic::BoolAnd(
        Term::intrinsic(Intrinsic::nat_eql(lit(2), to_nat_of(k))),
        Term::intrinsic(Intrinsic::bytes_eql(
            Term::intrinsic(Intrinsic::BytesConcat {
                operands: vec![run_bytes(&[3]), a],
            }),
            b,
        )),
    ));
    assert_eq!(folded, expected, "a literal run opens with its first byte");
}

/// The controls: a side that opens with no byte it shows, a bare run, leaves the pair neutral, and so does a pair the peel hands back as it was given — the bare side it wraps comes back bare, and following it would wrap it again without end.
#[test]
fn a_pair_no_byte_opens_stays_neutral() {
    let (a, b, h) = (sym(0, "a"), sym(1, "b"), sym(2, "h"));

    let against_literal = Intrinsic::bytes_eql(a.clone(), run_bytes(&[1]));
    let folded = fold(Term::intrinsic(against_literal.clone()));
    assert_eq!(
        folded,
        Term::intrinsic(against_literal),
        "`a == 0x[1]` stays as it is"
    );

    let against_cons = Intrinsic::bytes_eql(a, cons(h, b));
    let folded = fold(Term::intrinsic(against_cons.clone()));
    assert!(
        matches!(&*folded, Subterm::Intrinsic(Intrinsic::BytesEql(..))),
        "`a == 0x[h, ..b]` stays a comparison while `a` shows no byte"
    );
}

/// **An update is located where a read is.** Over every grouping of a run, the element read back at the index written is the one written, every other is the one there before, and the length is the run's: `set` narrows into the operand `get` reads from, so the two cannot disagree on where an index lies.
#[test]
fn an_update_reads_back_however_its_run_is_grouped() {
    let whole: &[u32] = &[1, 2, 3, 4, 5];
    let elem = symbol(1000, "T");
    let written = symbol(77, "x");
    let concat = |parts: Vec<Term>| {
        Term::intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: parts,
        })
    };

    let groupings = [
        list_of(whole),
        concat(vec![list_of(&whole[..2]), list_of(&whole[2..])]),
        concat(vec![
            concat(vec![list_of(&whole[..1]), list_of(&whole[1..2])]),
            list_of(&whole[2..]),
        ]),
    ];

    for spelling in groupings {
        for index in 0..whole.len() {
            let updated = Term::intrinsic(Intrinsic::list_set(
                elem.clone(),
                spelling.clone(),
                lit(index as u32),
                written.clone(),
                qed(),
            ));
            let length = reduce_intrinsic(
                &mut Folding,
                &Intrinsic::ListLen {
                    element: elem.clone(),
                    list: updated.clone(),
                },
            )
            .expect("a length over an update reduces");

            assert_eq!(
                length,
                Subterm::Intrinsic(Intrinsic::Nat(Nat::new(whole.len()))),
                "an update at {index} keeps the length",
            );

            for (at, before) in whole.iter().enumerate() {
                let read =
                    Intrinsic::list_get(elem.clone(), updated.clone(), lit(at as u32), qed());
                let element = reduce_intrinsic(&mut Folding, &read).expect("an index reduces");
                let expected = match at == index {
                    true => written.clone(),
                    false => symbol(*before, "e"),
                };

                assert_eq!(
                    element,
                    Term::unwrap_or_clone(expected),
                    "index {at} after an update at {index} is the same however the run is grouped",
                );
            }
        }
    }
}

/// An index past the end of a run measured whole writes nothing: the update stays a node, as a read past the end does, and no element is invented for it.
#[test]
fn an_update_past_the_end_of_a_run_is_stuck() {
    let elem = symbol(1000, "T");
    let split = Term::intrinsic(Intrinsic::ListConcat {
        element: elem.clone(),
        operands: vec![list_of(&[1]), list_of(&[2])],
    });

    for spelling in [list_of(&[1, 2]), split] {
        let update = Intrinsic::list_set(elem.clone(), spelling, lit(2), symbol(77, "x"), qed());
        let reduced = reduce_intrinsic(&mut Folding, &update).expect("an update reduces");

        assert!(
            matches!(reduced, Subterm::Intrinsic(Intrinsic::ListSet { .. })),
            "an update past the end is stuck: {reduced:?}",
        );
    }
}

/// **A part of unknown length is never counted as empty.** `set([1] ++ xs ++ [2], 1, x)` steps past the `[1]` it measures and is the rest's update at the distance left, `[1] ++ set(xs ++ [2], 0, x)`, whatever `xs` holds; read as empty, `xs` would put index 1 on the `2`, writing `[1] ++ xs ++ [x]`, which is the value only where `xs` is empty.
#[test]
fn an_update_past_a_part_of_unknown_length_is_the_rests() {
    let elem = symbol(1000, "T");
    let xs = symbol(0, "xs");
    let concat = |parts: Vec<Term>| {
        Term::intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: parts,
        })
    };
    let set = |list: Term, index: u32| {
        Term::intrinsic(Intrinsic::list_set(
            elem.clone(),
            list,
            lit(index),
            symbol(77, "x"),
            qed(),
        ))
    };

    assert_eq!(
        fold(set(
            concat(vec![list_of(&[1]), xs.clone(), list_of(&[2])]),
            1
        )),
        fold(concat(vec![
            list_of(&[1]),
            set(concat(vec![xs, list_of(&[2])]), 0),
        ])),
    );
}

// A fill of nought is the empty word whatever its byte, `replicate`'s own step at nought, and so no first operand of a concatenation: a fill left standing for want of a literal byte would be an operand the concatenation's definition could not read past.
#[test]
fn a_fill_of_nought_is_the_empty_word_whatever_its_byte() {
    let byte = Term::free_var(&Free::local(0, Some("b")));
    let bytes = Term::free_var(&Free::local(1, Some("bs")));
    let empty: Term = Subterm::Intrinsic(Intrinsic::Bytes(Binary::empty())).into();
    let fill = Intrinsic::bytes_replicate(Term::intrinsic(Intrinsic::Nat(Nat::Zero)), byte);

    let folded = reduce_intrinsic(&mut Folding, &fill).expect("a fill reduces");
    assert_eq!(Term::from(folded), empty);

    let before = Intrinsic::BytesConcat {
        operands: vec![Term::intrinsic(fill), bytes.clone()],
    };
    let folded = reduce_intrinsic(&mut Folding, &before).expect("a concatenation reduces");
    assert_eq!(Term::from(folded), bytes);
}
