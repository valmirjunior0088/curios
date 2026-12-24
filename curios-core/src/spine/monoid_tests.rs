//! The front two values of `Bytes` or of `List` are read by: how a literal run is grouped, what an operand no generator is read off leaves unread, the generators the reading may and may not hold apart, and a fill against the cons it equals.

use {
    super::{test_support::*, *},
    curios_num::Binary,
};

fn bytes(run: impl Into<Vec<u8>>) -> Term {
    Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(run.into())))
}

fn nats(run: impl IntoIterator<Item = u32>) -> Term {
    let elems = run.into_iter().map(|n| sym(n, "e")).collect();
    Term::intrinsic(Intrinsic::List {
        element: sym(1000, "T"),
        items: elems,
    })
}

// **How a literal run is grouped is invisible to the reading, and that is the premise the fusion cap rests on.** Reduction fuses an all-literal concatenation into one value up to the cap and leaves the `Concat` node standing past it, so a capped spelling and the literal it would have fused to must still decide equal. They do because a reading takes a value a stretch at a time, whatever operand a generator sits in.
//
// A trailing symbolic operand is what makes this a test rather than a tautology: without it both sides are all-literal, reduction fuses each into one value on the way in, and the assertion holds without the peel having decided anything. With it, neither side fuses and the peel is the only thing that can equate them.
#[test]
fn a_literal_run_split_across_operands_is_the_whole_run() {
    let tail = sym(0, "b");

    let split = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30, 0x31]), bytes([0x32, 0x33]), tail.clone()],
    };
    let whole = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30, 0x31, 0x32, 0x33]), tail],
    };

    assert!(
        matches!(peeled_sequence(&split, &whole), Some(Deduction::Equal)),
        "a run split across operands is the run"
    );
}

// The same premise one level deeper, over the shape the cap actually produces. An accumulation appends to its own result, so what it builds is *left-nested* — `concat(concat(concat(a, b), c), d)` — never a flat operand list. A reading enters a concatenation it meets as an operand, or the cap would hold for a spelling nobody writes.
#[test]
fn a_left_nested_literal_run_is_the_flat_run() {
    let tail = sym(0, "b");
    let nest = |left: Term, right: Term| {
        Term::intrinsic(Intrinsic::BytesConcat {
            operands: vec![left, right],
        })
    };

    let nested = Intrinsic::BytesConcat {
        operands: vec![
            nest(
                nest(bytes([0x30]), bytes([0x31, 0x32])),
                bytes([0x33, 0x34, 0x35]),
            ),
            tail.clone(),
        ],
    };
    let flat = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30, 0x31, 0x32, 0x33, 0x34, 0x35]), tail],
    };

    assert!(
        matches!(peeled_sequence(&nested, &flat), Some(Deduction::Equal)),
        "a nesting of runs read to their ends is the run"
    );
}

// The `List` twin. Its literal runs hold *terms* rather than decided bytes, so the elements here are symbols compared as written — which is all the premise needs, since regrouping never changes an element, only which run it sits in.
#[test]
fn an_element_run_split_across_operands_is_the_whole_run() {
    let tail = sym(0, "xs");

    let split = Intrinsic::ListConcat {
        element: sym(1000, "T"),
        operands: vec![nats([1, 2]), nats([3]), nats([4, 5]), tail.clone()],
    };
    let whole = Intrinsic::ListConcat {
        element: sym(1000, "T"),
        operands: vec![nats([1, 2, 3, 4, 5]), tail],
    };

    assert!(
        matches!(peeled_sequence(&split, &whole), Some(Deduction::Equal)),
        "a run split across operands is the run"
    );
}

// The control the three above would be worthless without: the peel must not decide *everything* equal. Regrouping preserves the order of the generators, so a genuine reordering has to clash rather than merge.
#[test]
fn a_reordered_run_is_apart() {
    let split = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30]), bytes([0x31])],
    };
    let swapped = bytes([0x31, 0x30]);

    assert!(
        matches!(
            peeled_sequence(&split, as_intrinsic(&swapped)),
            Some(Deduction::Impossible)
        ),
        "`0x30 ++ 0x31` is not `0x31 0x30`"
    );
}

// What follows the generators two values share is handed back for the caller to compare, each side's as one value.
#[test]
fn a_shared_run_leaves_what_follows_it() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));

    let this = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30, 0x31]), x.clone()],
    };
    let that = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30]), bytes([0x31]), y.clone(), bytes([0x32])],
    };

    let Some(Deduction::Equivalent((left, right))) = peeled_sequence(&this, &that) else {
        panic!("two values that open with one run leave what follows it")
    };
    assert_eq!(left, x);
    assert_eq!(
        right,
        Term::intrinsic(Intrinsic::BytesConcat {
            operands: vec![y, bytes([0x32])],
        })
    );
}

// **A concatenation is read as its definition computes it, on its first operand, and no further.** `(x ++ 0x[30]) ++ y` and `x ++ 0x[30] ++ y` are one value by associativity, which is a lemma of `/std`'s `Bytes` proved by induction on `x`, and no step: nothing is read off `x`, so nothing of either side is, and the two are compared by their parts, which here differ.
#[test]
fn a_nesting_under_an_operand_that_stands_is_not_regrouped() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let cat = |operands: Vec<Term>| Intrinsic::BytesConcat { operands };

    let nested = cat(vec![
        Term::intrinsic(cat(vec![x.clone(), bytes([0x30])])),
        y.clone(),
    ]);
    let flat = cat(vec![x.clone(), bytes([0x30]), y.clone()]);

    assert!(
        matches!(peeled_sequence(&nested, &flat), Some(Deduction::Undecided)),
        "associativity under a standing operand is a lemma"
    );
    let Some([(_, first, other_first), (_, rest, other_rest)]) = sequence_parts(&nested, &flat)
    else {
        panic!("two concatenations that open with a standing operand are compared by their parts")
    };
    assert_eq!(first, Term::intrinsic(cat(vec![x.clone(), bytes([0x30])])));
    assert_eq!(other_first, x);
    assert_eq!(rest, y.clone());
    assert_eq!(other_rest, Term::intrinsic(cat(vec![bytes([0x30]), y])));
}

// The `List` twin of the parts: two concatenations whose first operands stand are one where those operands are and what follows them is, each pair compared at the list's type.
#[test]
fn two_concatenations_opening_with_standing_operands_are_compared_operand_by_operand() {
    let (xs, ys, e) = (sym(0, "xs"), sym(1, "ys"), sym(2, "e"));
    let elem = sym(1000, "T");
    let cat = |operands: Vec<Term>| Intrinsic::ListConcat {
        element: elem.clone(),
        operands,
    };
    let single = Term::intrinsic(Intrinsic::List {
        element: elem.clone(),
        items: vec![e].into(),
    });

    let this = cat(vec![xs.clone(), single.clone()]);
    let that = cat(vec![ys.clone(), single.clone()]);

    assert!(
        matches!(peeled_sequence(&this, &that), Some(Deduction::Undecided)),
        "a pair with unlike first operands is the caller's"
    );
    let list = Term::intrinsic(Intrinsic::list_type(elem));
    assert_eq!(
        sequence_parts(&this, &that),
        Some([(list.clone(), xs, ys), (list, single.clone(), single),])
    );
}

// Two elements that are different terms may still convert, so they are no clash: they come back as the pair to compare, at the element's type, beside what follows each.
#[test]
fn two_unlike_leading_elements_are_compared_with_what_follows_them() {
    let elem = sym(1000, "T");
    let tail = sym(0, "xs");
    let cat = |operands: Vec<Term>| Intrinsic::ListConcat {
        element: elem.clone(),
        operands,
    };

    let this = cat(vec![nats([1]), tail.clone()]);
    let that = cat(vec![nats([2]), tail.clone()]);

    assert!(
        matches!(peeled_sequence(&this, &that), Some(Deduction::Undecided)),
        "two elements as written are no clash"
    );
    assert_eq!(
        sequence_parts(&this, &that),
        Some([
            (elem.clone(), sym(1, "e"), sym(2, "e")),
            (
                Term::intrinsic(Intrinsic::list_type(elem)),
                tail.clone(),
                tail
            ),
        ])
    );
}

// A run behind an operand that stands is never read: that `x ++ 0x[05]` holds a byte whatever `x` is follows from a length's sum over a concatenation, a lemma of `/std`'s `Bytes`, and nothing here holds the pair apart.
#[test]
fn a_run_behind_an_operand_that_stands_is_not_read_against_the_end() {
    let x = sym(0, "x");
    let suffixed = Intrinsic::BytesConcat {
        operands: vec![x, bytes([0x05])],
    };

    assert!(
        matches!(
            peeled_sequence(&suffixed, as_intrinsic(&bytes([]))),
            Some(Deduction::Undecided)
        ),
        "nothing is read past an operand that stands"
    );
}

// A symbolic byte is one generator whatever it is, so the value of one against the end is a clash, as a constructor's application against another constructor is.
#[test]
fn a_symbolic_byte_against_the_end_is_apart() {
    let c = sym(1, "c");
    let one = Intrinsic::bytes_append(bytes([]), c);

    assert!(
        matches!(
            peeled_sequence(&one, as_intrinsic(&bytes([]))),
            Some(Deduction::Impossible)
        ),
        "a generator is no end"
    );
}

// A fill is the one packed shape whose leading generator is known without its length being: `replicate(n + 1, a)` certainly starts with `a` however large `n` is. Comparing it against the cons it equals by its atom and a fill one shorter is what lets a proof induct on a fill's count.
#[test]
fn a_fill_of_a_successor_is_compared_as_its_atom_before_a_shorter_fill() {
    let count = sym(0, "n");
    let tail = sym(1, "t");
    let atom = Term::intrinsic(Intrinsic::Byte(0x30));

    let fill = |n: Term| {
        Term::intrinsic(Intrinsic::BytesReplicate {
            count: n,
            atom: atom.clone(),
        })
    };

    // `replicate(n + 1, a) ++ t` against `[a] ++ replicate(n, a) ++ t`.
    let filled = Intrinsic::BytesConcat {
        operands: vec![
            fill(Term::intrinsic(Intrinsic::Nat(nat_of(1, count.clone())))),
            tail.clone(),
        ],
    };
    let consed = Intrinsic::BytesConcat {
        operands: vec![bytes([0x30]), fill(count.clone()), tail.clone()],
    };

    let rest = Term::intrinsic(Intrinsic::BytesConcat {
        operands: vec![fill(count), tail],
    });
    assert_eq!(
        sequence_parts(&filled, &consed),
        Some([
            (Term::intrinsic(Intrinsic::ByteType), atom.clone(), atom),
            (Term::intrinsic(Intrinsic::BytesType), rest.clone(), rest),
        ]),
        "a fill of a successor is its atom over a shorter fill"
    );
}

// The other half of the same rule, and the one that keeps it sound: a count carrying no floor might be zero, so the fill might be empty and its leading generator is *not* known. Declining is the refusing direction — the caller falls back to a structural comparison — where clashing would call two equal values unequal.
#[test]
fn a_fill_whose_count_is_no_successor_opens_with_no_generator() {
    let count = sym(0, "n");
    let atom = Term::intrinsic(Intrinsic::Byte(0x30));

    let fill = Intrinsic::BytesReplicate {
        count: count.clone(),
        atom: atom.clone(),
    };
    let consed = Intrinsic::BytesConcat {
        operands: vec![
            bytes([0x30]),
            Term::intrinsic(Intrinsic::BytesReplicate { count, atom }),
        ],
    };

    assert!(
        matches!(peeled_sequence(&fill, &consed), Some(Deduction::Undecided)),
        "a fill that might be empty exposes no generator to clash on"
    );
    assert_eq!(sequence_parts(&fill, &consed), None);
}
