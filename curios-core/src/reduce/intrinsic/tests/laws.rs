//! Every peel verdict and open fold law, checked at every closed instantiation.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::{
        spine::test_support::{peeled_sequence, sequence_parts},
        *,
    },
    curios_num::Integer,
};

// Soundness gate for what two naturals conclude by their constructors (`peel_intrinsic`), over values.
//
// Each verdict is believed by a different consumer, so each has its own obligation. A `Deduction::Equal` reaches conversion as a definitional equation, and congruence carries a false one to `False`. A `Deduction::Impossible` reaches inversion as *impossible*, which excuses an omitted arm. A `Deduction::Equivalent` replaces the pair by its residuals, so those must hold exactly where the pair does. And a pair the constructors do not decide, two sums among them, claims nothing: that `x + y` is `y + x` is a law.
//
// So each verdict is checked against ground truth at every closed instantiation of its symbols, which is the only thing that can distinguish a valid equation from a plausible one.
#[test]
fn every_nat_peel_verdict_holds_at_every_closed_instantiation() {
    let (first, second, third) = (
        Free::local(0, Some("x")),
        Free::local(1, Some("y")),
        Free::local(2, Some("z")),
    );
    let (x, y, z) = (
        Term::free_var(&first),
        Term::free_var(&second),
        Term::free_var(&third),
    );

    let value_at = |term: &Term, a: u32, b: u32, c: u32| {
        let closed = at(term.clone(), &first, lit(a));
        let closed = at(closed, &second, lit(b));
        let closed = fold(at(closed, &third, lit(c)));
        let (floor, inner) = Nat::decompose(&closed);
        assert!(Nat::is_zero(&inner), "a closed Nat folds to a literal");
        floor
    };

    let cases = [
        (
            "x + y + 1 ~ y + x + 1",
            fold(plus(plus(x.clone(), y.clone()), lit(1))),
            fold(plus(plus(y.clone(), x.clone()), lit(1))),
        ),
        (
            "x + 2 ~ x + 1",
            fold(plus(x.clone(), lit(2))),
            fold(plus(x.clone(), lit(1))),
        ),
        (
            "x + 1 ~ y + 1",
            fold(plus(x.clone(), lit(1))),
            fold(plus(y.clone(), lit(1))),
        ),
        (
            "x + x + 1 ~ x + 1",
            fold(plus(plus(x.clone(), x.clone()), lit(1))),
            fold(plus(x.clone(), lit(1))),
        ),
        (
            "x + y + 3 ~ y + 1",
            fold(plus(plus(x.clone(), y.clone()), lit(3))),
            fold(plus(y.clone(), lit(1))),
        ),
        (
            "x + x + y + 1 ~ x + y + 1",
            fold(plus(plus(plus(x.clone(), x.clone()), y.clone()), lit(1))),
            fold(plus(plus(x.clone(), y.clone()), lit(1))),
        ),
        ("0 ~ x + 1", lit(0), fold(plus(x.clone(), lit(1)))),
        ("2 ~ 2", lit(2), lit(2)),
        ("2 ~ 5", lit(2), lit(5)),
        (
            "2·x + 1 ~ x + x + 1",
            fold(plus(scaled(2, x.clone()), lit(1))),
            fold(plus(plus(x.clone(), x.clone()), lit(1))),
        ),
        // Two sums, and a successor over a sum against the sum: no constructor of either decides them.
        (
            "x + y + z ~ x + (y + z)",
            fold(plus(plus(x.clone(), y.clone()), z.clone())),
            fold(plus(x.clone(), plus(y.clone(), z.clone()))),
        ),
        (
            "x + y ~ y + x",
            fold(plus(x.clone(), y.clone())),
            fold(plus(y.clone(), x.clone())),
        ),
        (
            "x + y + 1 ~ x + y",
            fold(plus(plus(x.clone(), y.clone()), lit(1))),
            fold(plus(x.clone(), y.clone())),
        ),
        (
            "x + y ~ x + z",
            fold(plus(x.clone(), y.clone())),
            fold(plus(x.clone(), z.clone())),
        ),
        ("x + y ~ z", fold(plus(x.clone(), y.clone())), z.clone()),
    ];

    let (mut equal, mut clash, mut carried, mut stuck) = (0, 0, 0, 0);

    for (label, left, right) in cases {
        let peel = match (&*left, &*right) {
            (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) => peel_intrinsic(this, that),
            _ => None,
        }
        .unwrap_or(Deduction::Undecided);

        match &peel {
            Deduction::Equal => equal += 1,
            Deduction::Impossible => clash += 1,
            Deduction::Equivalent(_) => carried += 1,
            Deduction::Undecided => stuck += 1,
        }

        for a in [0u32, 1, 2, 5] {
            for b in [0u32, 1, 2, 5] {
                for c in [0u32, 1, 2, 5] {
                    let agree = value_at(&left, a, b, c) == value_at(&right, a, b, c);

                    match &peel {
                        Deduction::Equal => assert!(
                            agree,
                            "`{label}` was decided equal but differs at x = {a}, y = {b}, z = {c}"
                        ),
                        Deduction::Impossible => assert!(
                            !agree,
                            "`{label}` was decided impossible but holds at x = {a}, y = {b}, z = {c}"
                        ),
                        Deduction::Equivalent((residual_left, residual_right)) => assert_eq!(
                            value_at(residual_left, a, b, c) == value_at(residual_right, a, b, c),
                            agree,
                            "`{label}`'s residuals disagree with the pair they replaced at x = {a}, y = {b}, z = {c}",
                        ),
                        // An undecided pair claims nothing about its values, so there is nothing to check against ground truth: the count below is what holds the case in the grid.
                        Deduction::Undecided => {}
                    }
                }
            }
        }
    }

    // Every verdict above holds vacuously of a grid that reaches only one of them, and `Equivalent` is the one a shape falls to when nothing fires — so a grid that decided nothing would pass while checking nothing. This is the count that says otherwise.
    // `2·x + 1 ~ x + x + 1` is `Equivalent`: the successor both sides share comes off and `2·x ~ x + x` is what is left, which the peel says nothing of.
    assert_eq!(
        (equal, clash, carried, stuck),
        (1, 2, 7, 5),
        "the grid stopped reaching every peel verdict",
    );
}

// Soundness gate for what two `Bytes` values read from their fronts conclude, over values — the `Bytes` half of what `every_nat_peel_verdict_holds_at_every_closed_instantiation` states for `Nat`, since a reading's steps are otherwise argued only in code comments.
//
// Each conclusion has its own obligation. An `Equal` reaches conversion as a definitional equation, an `Impossible` reaches inversion as an arm nothing reaches, and an `Equivalent` hands its residuals over in the pair's place, so they must hold exactly where the pair does. The parts a pair is compared by where nothing is read off it are a sufficient condition alone, conversion's and never inversion's: where both hold, the pair must.
//
// The shapes reach every step a reading takes — literal bytes against literal bytes, one symbolic generator against itself, a nesting entered at its front, a fill of a successor count opened once — and beside them the pairs a reading leaves to a law: an operand standing first on one side only, a run behind a standing operand against the empty value, a fill whose count carries no floor. Those conclude nothing, and the grid holds them so that a reading which starts to decide one is checked at the instantiation that refutes it.
#[test]
fn every_bytes_peel_verdict_holds_at_every_closed_instantiation() {
    let bytes_left = Free::local(0, Some("x"));
    let bytes_right = Free::local(1, Some("y"));
    let byte_free = Free::local(2, Some("c"));
    let count_free = Free::local(3, Some("n"));
    let x = Term::free_var(&bytes_left);
    let y = Term::free_var(&bytes_right);
    let c = Term::free_var(&byte_free);
    let n = Term::free_var(&count_free);

    let cat = |parts: Vec<Term>| Term::intrinsic(Intrinsic::BytesConcat { operands: parts });
    let chunk = Term::intrinsic(Intrinsic::bytes_append(run_bytes(&[]), c.clone()));
    let fill = |count: Term| {
        Term::intrinsic(Intrinsic::BytesReplicate {
            count,
            atom: c.clone(),
        })
    };
    // A count written as the successor it is: `peel_succ` reads the floor a reduced `n + k` carries, which is what a fill has to expose to be opened at all.
    let over =
        |floor: u32, inner: Term| Term::intrinsic(Intrinsic::Nat(Nat::Succ(floor.into(), inner)));

    let cases = [
        (
            "0x[05] ++ x ~ 0x[05] ++ x",
            cat(vec![run_bytes(&[5]), x.clone()]),
            cat(vec![run_bytes(&[5]), x.clone()]),
        ),
        // A nesting is entered at its front, so what follows the byte read is one term on both sides.
        (
            "(0x[05] ++ x) ++ y ~ 0x[05] ++ x ++ y",
            cat(vec![cat(vec![run_bytes(&[5]), x.clone()]), y.clone()]),
            cat(vec![run_bytes(&[5]), x.clone(), y.clone()]),
        ),
        (
            "0x[05] ++ x ~ 0x[09] ++ x",
            cat(vec![run_bytes(&[5]), x.clone()]),
            cat(vec![run_bytes(&[9]), x.clone()]),
        ),
        ("append(0x[], c) ~ 0x[]", chunk.clone(), run_bytes(&[])),
        // A fill of a successor count opens with its atom, whatever the atom is, which the empty value does not.
        (
            "replicate(n + 2, c) ~ 0x[]",
            fill(over(2, n.clone())),
            run_bytes(&[]),
        ),
        (
            "0x[05] ++ x ~ 0x[05] ++ y",
            cat(vec![run_bytes(&[5]), x.clone()]),
            cat(vec![run_bytes(&[5]), y.clone()]),
        ),
        (
            "0x[0509] ~ 0x[05] ++ x",
            run_bytes(&[5, 9]),
            cat(vec![run_bytes(&[5]), x.clone()]),
        ),
        (
            "append(0x[], c) ++ x ~ append(0x[], c) ++ y",
            cat(vec![chunk.clone(), x.clone()]),
            cat(vec![chunk.clone(), y.clone()]),
        ),
        // Two concatenations that each open with a standing operand are compared operand by operand.
        (
            "x ++ 0x[05] ~ x ++ 0x[05]",
            cat(vec![x.clone(), run_bytes(&[5])]),
            cat(vec![x.clone(), run_bytes(&[5])]),
        ),
        (
            "x ++ 0x[05] ~ x ++ 0x[09]",
            cat(vec![x.clone(), run_bytes(&[5])]),
            cat(vec![x.clone(), run_bytes(&[9])]),
        ),
        // Operands that pair off differently on the two sides: the parts hold only where `x` and `y` are one value, and there the pair does.
        (
            "(x ++ 0x[05]) ++ y ~ y ++ 0x[05] ++ x",
            cat(vec![cat(vec![x.clone(), run_bytes(&[5])]), y.clone()]),
            cat(vec![y.clone(), run_bytes(&[5]), x.clone()]),
        ),
        (
            "x ++ 0x[05] ++ y ~ y ++ 0x[05] ++ x",
            cat(vec![x.clone(), run_bytes(&[5]), y.clone()]),
            cat(vec![y.clone(), run_bytes(&[5]), x.clone()]),
        ),
        // A literal byte against a symbolic one is a pair of generators, held where the symbol takes that byte.
        ("0x[05] ~ append(0x[], c)", run_bytes(&[5]), chunk.clone()),
        // A fill of a successor count is its atom over a fill one shorter, `replicate`'s second equation.
        (
            "replicate(n + 1, c) ~ append(0x[], c) ++ replicate(n, c)",
            fill(over(1, n.clone())),
            cat(vec![chunk.clone(), fill(n.clone())]),
        ),
        // Left to a law, each: a standing operand first on one side only says nothing of where the other's byte falls.
        (
            "0x[05] ++ x ~ x ++ 0x[05]",
            cat(vec![run_bytes(&[5]), x.clone()]),
            cat(vec![x.clone(), run_bytes(&[5])]),
        ),
        // Whatever `x` takes, the left side holds a byte the empty value does not, which is a length's sum over a concatenation and no step of a reading.
        (
            "x ++ 0x[05] ~ 0x[]",
            cat(vec![x.clone(), run_bytes(&[5])]),
            run_bytes(&[]),
        ),
        // A fill whose count carries no floor may be empty, and the two sides agree at `n = 0`, so a clash here is refuted at that count.
        ("replicate(n, c) ~ 0x[]", fill(n.clone()), run_bytes(&[])),
    ];

    let as_intrinsic = |term: &Term| match &**term {
        Subterm::Intrinsic(intrinsic) => intrinsic.clone(),
        other => unreachable!("every side of the grid is an intrinsic, got {other:?}"),
    };

    let runs: [&[u8]; 5] = [&[], &[5], &[9], &[9, 8], &[1, 1]];
    // Five is the byte a literal generator is compared with, and zero the count that makes the fill control's two sides agree.
    let bytes = [0u8, 5, 255];
    let counts: [u32; 3] = [0, 1, 3];

    let (mut equal, mut clash, mut carried, mut parted, mut stuck) = (0, 0, 0, 0, 0);

    for (label, left, right) in &cases {
        let peel = peeled_sequence(&as_intrinsic(left), &as_intrinsic(right))
            .expect("two Bytes values are read together");
        let parts = match &peel {
            Deduction::Undecided => sequence_parts(&as_intrinsic(left), &as_intrinsic(right)),
            _ => None,
        };

        match (&peel, &parts) {
            (Deduction::Equal, _) => equal += 1,
            (Deduction::Impossible, _) => clash += 1,
            (Deduction::Equivalent(_), _) => carried += 1,
            (Deduction::Undecided, Some(_)) => parted += 1,
            (Deduction::Undecided, None) => stuck += 1,
        }

        for left_run in runs {
            for right_run in runs {
                for byte_value in bytes {
                    for count in counts {
                        let close = |term: &Term| {
                            let term = at(term.clone(), &bytes_left, run_bytes(left_run));
                            let term = at(term, &bytes_right, run_bytes(right_run));
                            let term = at(
                                term,
                                &byte_free,
                                Term::intrinsic(Intrinsic::Byte(byte_value)),
                            );
                            bytes_value(at(term, &count_free, lit(count)))
                        };

                        let agree = close(left) == close(right);

                        match &peel {
                            Deduction::Equal => assert!(
                                agree,
                                "`{label}` was decided equal but differs at x = {left_run:?}, y = {right_run:?}, c = {byte_value}, n = {count}",
                            ),
                            Deduction::Impossible => assert!(
                                !agree,
                                "`{label}` was decided impossible but holds at x = {left_run:?}, y = {right_run:?}, c = {byte_value}, n = {count}",
                            ),
                            Deduction::Equivalent((residual_left, residual_right)) => {
                                assert_eq!(
                                    close(residual_left) == close(residual_right),
                                    agree,
                                    "`{label}`'s residuals disagree with the pair they replaced at x = {left_run:?}, y = {right_run:?}, c = {byte_value}, n = {count}",
                                )
                            }
                            Deduction::Undecided => {
                                if let Some(parts) = &parts
                                    && parts
                                        .iter()
                                        .all(|(_, this, that)| close(this) == close(that))
                                {
                                    assert!(
                                        agree,
                                        "`{label}`'s parts hold where the pair does not at x = {left_run:?}, y = {right_run:?}, c = {byte_value}, n = {count}",
                                    );
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    assert_eq!(
        (equal, clash, carried, parted, stuck),
        (2, 3, 3, 6, 3),
        "the grid stopped reaching every conclusion of a reading",
    );
}

// The `List` half of the grid above, separate because the two carriers differ exactly where a copied rule would be wrong: a `List` literal holds *terms*, so two elements that differ as written may still be one value, and a reading never holds them apart. `[a + b]` against `[b + a]` is a pair of generators handed to conversion, never a clash, while a run against the empty value still is one, a length being read off the spelling.
#[test]
fn every_list_peel_verdict_holds_at_every_closed_instantiation() {
    let list_left = Free::local(0, Some("xs"));
    let list_right = Free::local(1, Some("ys"));
    let nat_a = Free::local(2, Some("a"));
    let nat_b = Free::local(3, Some("b"));
    let xs = Term::free_var(&list_left);
    let ys = Term::free_var(&list_right);
    let a = Term::free_var(&nat_a);
    let b = Term::free_var(&nat_b);

    let elem = symbol(1000, "T");
    let cat = |parts: Vec<Term>| {
        Term::intrinsic(Intrinsic::ListConcat {
            element: elem.clone(),
            operands: parts,
        })
    };
    let one = |element: Term| {
        Term::intrinsic(Intrinsic::List {
            element: elem.clone(),
            items: vec![element].into(),
        })
    };

    let cases = [
        (
            "[7] ++ xs ~ [7] ++ xs",
            cat(vec![nat_list(&[7]), xs.clone()]),
            cat(vec![nat_list(&[7]), xs.clone()]),
        ),
        // A run against the empty value is a clash whatever its element is.
        ("[a] ~ []", one(a.clone()), nat_list(&[])),
        (
            "[7] ++ xs ~ [7] ++ ys",
            cat(vec![nat_list(&[7]), xs.clone()]),
            cat(vec![nat_list(&[7]), ys.clone()]),
        ),
        (
            "[7, 8] ~ [7] ++ xs",
            nat_list(&[7, 8]),
            cat(vec![nat_list(&[7]), xs.clone()]),
        ),
        // A run longer than another is held apart where the shorter ends.
        ("[7, 8] ~ [7]", nat_list(&[7, 8]), nat_list(&[7])),
        // One number spelled two ways: no element is read off as written, and the pair of generators is conversion's to compare.
        (
            "[a + b] ++ xs ~ [b + a] ++ xs",
            cat(vec![one(plus(a.clone(), b.clone())), xs.clone()]),
            cat(vec![one(plus(b.clone(), a.clone())), xs.clone()]),
        ),
        // The same behind a nesting, whose front is entered: what follows the element is one concatenation on both sides.
        (
            "([a + b] ++ xs) ++ ys ~ [b + a] ++ xs ++ ys",
            cat(vec![
                cat(vec![one(plus(a.clone(), b.clone())), xs.clone()]),
                ys.clone(),
            ]),
            cat(vec![
                one(plus(b.clone(), a.clone())),
                xs.clone(),
                ys.clone(),
            ]),
        ),
        (
            "xs ++ [7] ~ xs ++ []",
            cat(vec![xs.clone(), nat_list(&[7])]),
            cat(vec![xs.clone(), nat_list(&[])]),
        ),
        (
            "xs ++ [a] ~ ys ++ [b]",
            cat(vec![xs.clone(), one(a.clone())]),
            cat(vec![ys.clone(), one(b.clone())]),
        ),
        // Left to a law: a standing operand first on one side only.
        (
            "xs ++ [7] ~ [7] ++ xs",
            cat(vec![xs.clone(), nat_list(&[7])]),
            cat(vec![nat_list(&[7]), xs.clone()]),
        ),
    ];

    let as_intrinsic = |term: &Term| match &**term {
        Subterm::Intrinsic(intrinsic) => intrinsic.clone(),
        other => unreachable!("every side of the grid is an intrinsic, got {other:?}"),
    };

    let runs: [&[u32]; 4] = [&[], &[8], &[7, 8], &[1, 2]];

    let (mut equal, mut clash, mut carried, mut parted, mut stuck) = (0, 0, 0, 0, 0);

    for (label, left, right) in &cases {
        let peel = peeled_sequence(&as_intrinsic(left), &as_intrinsic(right))
            .expect("two List values are read together");
        let parts = match &peel {
            Deduction::Undecided => sequence_parts(&as_intrinsic(left), &as_intrinsic(right)),
            _ => None,
        };

        match (&peel, &parts) {
            (Deduction::Equal, _) => equal += 1,
            (Deduction::Impossible, _) => clash += 1,
            (Deduction::Equivalent(_), _) => carried += 1,
            (Deduction::Undecided, Some(_)) => parted += 1,
            (Deduction::Undecided, None) => stuck += 1,
        }

        for left_run in runs {
            for right_run in runs {
                for first in [0u32, 1, 2] {
                    for second in [0u32, 1, 2] {
                        let close = |term: &Term| {
                            let term = at(term.clone(), &list_left, nat_list(left_run));
                            let term = at(term, &list_right, nat_list(right_run));
                            let term = at(term, &nat_a, lit(first));
                            closed_value(at(term, &nat_b, lit(second)))
                        };

                        let agree = close(left) == close(right);

                        match &peel {
                            Deduction::Equal => assert!(
                                agree,
                                "`{label}` was decided equal but differs at xs = {left_run:?}, ys = {right_run:?}, a = {first}, b = {second}",
                            ),
                            Deduction::Impossible => assert!(
                                !agree,
                                "`{label}` was decided impossible but holds at xs = {left_run:?}, ys = {right_run:?}, a = {first}, b = {second}",
                            ),
                            Deduction::Equivalent((residual_left, residual_right)) => {
                                assert_eq!(
                                    close(residual_left) == close(residual_right),
                                    agree,
                                    "`{label}`'s residuals disagree with the pair they replaced at xs = {left_run:?}, ys = {right_run:?}, a = {first}, b = {second}",
                                )
                            }
                            Deduction::Undecided => {
                                if let Some(parts) = &parts
                                    && parts
                                        .iter()
                                        .all(|(_, this, that)| close(this) == close(that))
                                {
                                    assert!(
                                        agree,
                                        "`{label}`'s parts hold where the pair does not at xs = {left_run:?}, ys = {right_run:?}, a = {first}, b = {second}",
                                    );
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    assert_eq!(
        (equal, clash, carried, parted, stuck),
        (1, 2, 2, 4, 1),
        "the grid stopped reaching every conclusion of a reading",
    );
}

// Soundness gate for the steps a fold takes past literals: the successors a sum brings out, a product takes one at a time and a difference drops, each operation of an integer on the two forms, the complement undone, the empty window `slice(b, i, 0) = 0x[]` over a symbolic base and start, the cons peels of `len`, `get`, `slice`, `map` and `fold` over a symbolic tail and symbolic bounds, and an append as the concatenation it is defined as. Each case states the step's own reduct and holds the pair to two obligations. The open fold must land on exactly that reduct, which is what keeps a case from passing vacuously when a rule stops firing. And the original and the reduct must agree as values at every closed instantiation, which is what a definitional equation promises and the only thing a false one fails. Instantiations respect the operations' `/sys` preconditions (`i < len` for `get`, `s + l <= len` for `slice`), since a program outside them cannot be written.
//
// `map`'s ground truth is structural rather than numeric: the mapped function stays a free symbol, so both sides fold to element runs of identical stuck applications, and their agreement says no element was dropped, duplicated or reordered — which is the whole of what its step claims.
#[test]
fn every_step_preserves_the_value_at_every_closed_instantiation() {
    let nat_x = Free::local(0, Some("x"));
    let nat_y = Free::local(1, Some("y"));
    let bytes_base = Free::local(2, Some("b"));
    let bytes_tail = Free::local(3, Some("t"));
    let byte_free = Free::local(4, Some("c"));
    let nat_end = Free::local(5, Some("e"));
    let nat_start = Free::local(6, Some("s"));
    let list_base = Free::local(7, Some("xs"));
    let nat_elem = Free::local(8, Some("a"));
    let fun = Free::local(9, Some("f"));
    let int_i = Free::local(11, Some("i"));
    let nat_z = Free::local(12, Some("z"));
    let int_add = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntAdd(left, right));
    let int_sub = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntSub(left, right));
    let int_mul = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMul(left, right));
    let x = Term::free_var(&nat_x);
    let z = Term::free_var(&nat_z);
    let i = Term::free_var(&int_i);
    let boolean = |value: bool| Term::intrinsic(Intrinsic::Bool(value));
    let integer = |value: i32| Term::intrinsic(Intrinsic::Int(Integer::from(value)));
    let ints = || {
        vec![
            vec![(&int_i, integer(-3))],
            vec![(&int_i, integer(0))],
            vec![(&int_i, integer(5))],
        ]
    };
    let nats = || {
        vec![
            vec![(&nat_x, lit(0))],
            vec![(&nat_x, lit(1))],
            vec![(&nat_x, lit(6))],
        ]
    };
    let y = Term::free_var(&nat_y);
    let b = Term::free_var(&bytes_base);
    let t = Term::free_var(&bytes_tail);
    let c = Term::free_var(&byte_free);
    let e = Term::free_var(&nat_end);
    let s = Term::free_var(&nat_start);
    let xs = Term::free_var(&list_base);
    let a = Term::free_var(&nat_elem);
    let f = Term::free_var(&fun);

    let sub = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_sub(left, right));
    let mul = |left: Term, right: Term| Term::intrinsic(Intrinsic::nat_mul(left, right));
    let nat_div = |dividend: Term, divisor: Term, non_zero: Term| {
        Term::intrinsic(Intrinsic::NatDiv {
            dividend,
            divisor,
            non_zero,
        })
    };
    let nat_rem = |dividend: Term, divisor: Term, non_zero: Term| {
        Term::intrinsic(Intrinsic::NatRem {
            dividend,
            divisor,
            non_zero,
        })
    };
    let int_div = |dividend: Term, divisor: Term| {
        Term::intrinsic(Intrinsic::IntDiv {
            dividend,
            divisor,
            non_zero: qed(),
        })
    };
    // `%` at `Int`: the widening of Euclid's remainder, a natural.
    let int_rem = |dividend: Term, divisor: Term| {
        Term::intrinsic(Intrinsic::NatToInt(Term::intrinsic(Intrinsic::IntRem {
            dividend,
            divisor,
            non_zero: qed(),
        })))
    };
    let widen = |nat: Term| Term::intrinsic(Intrinsic::NatToInt(nat));
    let nat_pow = |base: Term, exponent: Term| Term::intrinsic(Intrinsic::NatPow(base, exponent));
    let nat_shr = |value: Term, count: Term| Term::intrinsic(Intrinsic::NatShr(value, count));
    let int_shr = |value: Term, count: Term| Term::intrinsic(Intrinsic::IntShr(value, count));
    // `-1 - natural`, the form of an integer below zero.
    let below = |natural: Term| int_sub(integer(-1), widen(natural));
    let next = plus(y.clone(), lit(1));
    let forms = || {
        vec![
            vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
            vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            vec![(&nat_x, lit(8)), (&nat_y, lit(2))],
            vec![(&nat_x, lit(3)), (&nat_y, lit(6))],
        ]
    };
    let int_abs = |operand: Term| Term::intrinsic(Intrinsic::IntAbs(operand));
    let narrow = |int: Term| {
        Term::intrinsic(Intrinsic::IntToNat {
            int,
            non_neg: qed(),
        })
    };
    let cat = |parts: Vec<Term>| Term::intrinsic(Intrinsic::BytesConcat { operands: parts });
    let bytes_slice = |base: Term, start: Term, count: Term| {
        Term::intrinsic(Intrinsic::bytes_slice(base, start, count, qed()))
    };
    let bytes_get =
        |base: Term, index: Term| Term::intrinsic(Intrinsic::bytes_get(base, index, qed()));
    let bytes_len = |base: Term| Term::intrinsic(Intrinsic::bytes_len(base));
    let chunk = Term::intrinsic(Intrinsic::bytes_append(run_bytes(&[]), c.clone()));
    let elem = symbol(1000, "T");
    let list_append = |base: Term, element: Term| {
        Term::intrinsic(Intrinsic::ListAppend {
            element: elem.clone(),
            list: base,
            item: element,
        })
    };
    let list_len = |base: Term| Term::intrinsic(Intrinsic::list_len(elem.clone(), base));
    let list_get = |base: Term, index: Term| {
        Term::intrinsic(Intrinsic::list_get(elem.clone(), base, index, qed()))
    };
    let list_cat = |parts: Vec<Term>| Term::intrinsic(Intrinsic::list_concat(elem.clone(), parts));
    let stepper = Free::local(15, Some("g"));
    let g = Term::free_var(&stepper);
    let seed = Free::local(16, Some("z"));
    let z_free = Term::free_var(&seed);
    let one_of = |item: Term| {
        Term::intrinsic(Intrinsic::List {
            element: elem.clone(),
            items: vec![item].into(),
        })
    };
    let list_fold = |base: Term, init: Term| {
        Term::intrinsic(Intrinsic::list_fold(
            elem.clone(),
            elem.clone(),
            base,
            init,
            g.clone(),
        ))
    };
    let list_slice = |base: Term, start: Term, count: Term| {
        Term::intrinsic(Intrinsic::list_slice(
            elem.clone(),
            base,
            start,
            count,
            qed(),
        ))
    };
    let list_map = |base: Term| {
        Term::intrinsic(Intrinsic::list_map(
            elem.clone(),
            elem.clone(),
            base,
            f.clone(),
        ))
    };
    let byte = |value: u8| Term::intrinsic(Intrinsic::Byte(value));

    let cases = vec![
        (
            "(x + 5) - 3 = x + 2",
            sub(plus(x.clone(), lit(5)), lit(3)),
            plus(x.clone(), lit(2)),
            vec![
                vec![(&nat_x, lit(0))],
                vec![(&nat_x, lit(1))],
                vec![(&nat_x, lit(9))],
            ],
        ),
        (
            "(x + 1) * 2 = x * 2 + 2",
            mul(plus(x.clone(), lit(1)), lit(2)),
            plus(mul(x.clone(), lit(2)), lit(2)),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(3))]],
        ),
        (
            "3 * (x + 2) = 3 * x + 6",
            mul(lit(3), plus(x.clone(), lit(2))),
            plus(mul(lit(3), x.clone()), lit(6)),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(3))]],
        ),
        // A product by one and by nought, from either side.
        (
            "1 * x = x",
            mul(lit(1), x.clone()),
            x.clone(),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(7))]],
        ),
        (
            "(x + 2) * 0 = 0",
            mul(plus(x.clone(), lit(2)), lit(0)),
            lit(0),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(7))]],
        ),
        (
            "0 * x = 0",
            mul(lit(0), x.clone()),
            lit(0),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(7))]],
        ),
        // Decided on the *length* alone, where a `(start, end)` window would compare two subjects — which is what a count buys.
        (
            "slice(b, e, 0) = 0x[]",
            bytes_slice(b.clone(), e.clone(), lit(0)),
            run_bytes(&[]),
            vec![
                vec![(&bytes_base, run_bytes(&[])), (&nat_end, lit(0))],
                vec![(&bytes_base, run_bytes(&[9, 8, 7])), (&nat_end, lit(2))],
                vec![(&bytes_base, run_bytes(&[9, 8, 7])), (&nat_end, lit(3))],
            ],
        ),
        (
            "slice(cons(c, b), 0, e + 1) = cons(c, 0x[]) ++ slice(b, 0, e)",
            bytes_slice(
                cat(vec![chunk.clone(), b.clone()]),
                lit(0),
                plus(e.clone(), lit(1)),
            ),
            cat(vec![
                chunk.clone(),
                bytes_slice(b.clone(), lit(0), e.clone()),
            ]),
            vec![
                vec![
                    (&bytes_base, run_bytes(&[])),
                    (&byte_free, byte(7)),
                    (&nat_end, lit(0)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(255)),
                    (&nat_end, lit(1)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(0)),
                    (&nat_end, lit(2)),
                ],
            ],
        ),
        (
            // Advancing the start leaves the count alone, which is the reparameterisation paying for itself: peeling the base is invariant for the window's own length, so nothing about it has to be recomputed to move it.
            "slice(cons(c, b), s + 1, e) = slice(b, s, e)",
            bytes_slice(
                cat(vec![chunk.clone(), b.clone()]),
                plus(s.clone(), lit(1)),
                e.clone(),
            ),
            bytes_slice(b.clone(), s.clone(), e.clone()),
            vec![
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_start, lit(0)),
                    (&nat_end, lit(0)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_start, lit(0)),
                    (&nat_end, lit(2)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_start, lit(1)),
                    (&nat_end, lit(1)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_start, lit(2)),
                    (&nat_end, lit(0)),
                ],
            ],
        ),
        (
            "get(cons(c, 0x[]), 0) = c",
            bytes_get(chunk.clone(), lit(0)),
            c.clone(),
            vec![
                vec![(&byte_free, byte(0))],
                vec![(&byte_free, byte(7))],
                vec![(&byte_free, byte(255))],
            ],
        ),
        (
            "get(cons(c, b), e + 1) = get(b, e)",
            bytes_get(cat(vec![chunk.clone(), b.clone()]), plus(e.clone(), lit(1))),
            bytes_get(b.clone(), e.clone()),
            vec![
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_end, lit(0)),
                ],
                vec![
                    (&bytes_base, run_bytes(&[8, 9])),
                    (&byte_free, byte(7)),
                    (&nat_end, lit(1)),
                ],
            ],
        ),
        // The steps a bitwise operation and a shift on ℕ take at a literal nought: `or` at a first operand that is nought, a left shift by no bits.
        (
            "or(0, x) = x",
            Term::intrinsic(Intrinsic::NatOr(lit(0), x.clone())),
            x.clone(),
            nats(),
        ),
        (
            "shl(x, 0) = x",
            Term::intrinsic(Intrinsic::NatShl(x.clone(), lit(0))),
            x.clone(),
            nats(),
        ),
        // The successors either side of a sum has come out in front, both sides of a difference drop the ones they share, and a product of two sums that hold one takes a step for each its first has.
        (
            "(x + 3) + (y + 2) = (x + y) + 5",
            plus(plus(x.clone(), lit(3)), plus(y.clone(), lit(2))),
            plus(plus(x.clone(), y.clone()), lit(5)),
            forms(),
        ),
        (
            "(x + 3) - (y + 1) = (x + 2) - y",
            sub(plus(x.clone(), lit(3)), plus(y.clone(), lit(1))),
            sub(plus(x.clone(), lit(2)), y.clone()),
            forms(),
        ),
        (
            "(x + 2) * (y + 1) = (y + (y + x * (y + 1))) + 2",
            mul(plus(x.clone(), lit(2)), plus(y.clone(), lit(1))),
            plus(
                plus(
                    y.clone(),
                    plus(y.clone(), mul(x.clone(), plus(y.clone(), lit(1)))),
                ),
                lit(2),
            ),
            forms(),
        ),
        // Each operation of an integer on the two forms, and a complement undone at a variable.
        (
            "below(x) + below(y) = below(x + y + 1)",
            int_add(below(x.clone()), below(y.clone())),
            below(plus(plus(x.clone(), y.clone()), lit(1))),
            forms(),
        ),
        (
            "x + below(y) = x - (y + 1)",
            int_add(widen(x.clone()), below(y.clone())),
            int_sub(widen(x.clone()), widen(next.clone())),
            forms(),
        ),
        (
            "(x + 1) - (y + 1) = x - y, widened",
            int_sub(widen(plus(x.clone(), lit(1))), widen(next.clone())),
            int_sub(widen(x.clone()), widen(y.clone())),
            forms(),
        ),
        (
            "below(x) * below(y) = (x + 1) * (y + 1)",
            int_mul(below(x.clone()), below(y.clone())),
            widen(mul(plus(x.clone(), lit(1)), next.clone())),
            forms(),
        ),
        (
            "and(below(x), below(y)) = below(or(x, y))",
            Term::intrinsic(Intrinsic::IntAnd(below(x.clone()), below(y.clone()))),
            below(Term::intrinsic(Intrinsic::NatOr(x.clone(), y.clone()))),
            forms(),
        ),
        (
            "xor(below(x), y) = below(xor(x, y))",
            Term::intrinsic(Intrinsic::IntXor(below(x.clone()), widen(y.clone()))),
            below(Term::intrinsic(Intrinsic::NatXor(x.clone(), y.clone()))),
            forms(),
        ),
        (
            "abs(below(x)) = x + 1",
            int_abs(below(x.clone())),
            plus(x.clone(), lit(1)),
            nats(),
        ),
        (
            "-1 - (-1 - i) = i",
            int_sub(integer(-1), int_sub(integer(-1), i.clone())),
            i.clone(),
            ints(),
        ),
        // A quotient and a remainder at ℕ take the case their defining equations are, as often as a literal divisor fits the dividend's floor and no further, and a zero dividend is below every divisor with a floor.
        (
            "0 / (x + 1) = 0",
            nat_div(lit(0), plus(x.clone(), lit(1)), qed()),
            lit(0),
            nats(),
        ),
        (
            "(x + 5) / 3 = (x + 2) / 3 + 1",
            nat_div(plus(x.clone(), lit(5)), lit(3), qed()),
            plus(nat_div(plus(x.clone(), lit(2)), lit(3), qed()), lit(1)),
            nats(),
        ),
        (
            "(x + 5) % 3 = (x + 2) % 3",
            nat_rem(plus(x.clone(), lit(5)), lit(3), qed()),
            nat_rem(plus(x.clone(), lit(2)), lit(3), qed()),
            nats(),
        ),
        // A right shift on ℕ steps as its defining equation does, once for each time the power of two at its count is seen to fit: a floor that holds two of them is two steps.
        (
            "shr(x + 9, 2) = shr(x + 1, 2) + 2",
            nat_shr(plus(x.clone(), lit(9)), lit(2)),
            plus(nat_shr(plus(x.clone(), lit(1)), lit(2)), lit(2)),
            nats(),
        ),
        // ℤ's division is a case on the form of each operand over ℕ's, `below(x)` being `-1 - x`: at each pair of forms the quotient and the remainder are the natural's by the divisor's magnitude, and a right shift is the natural's shift under the same form.
        (
            "x / (y + 1) = of_nat(x / (y + 1))",
            int_div(widen(x.clone()), widen(next.clone())),
            widen(nat_div(x.clone(), next.clone(), qed())),
            forms(),
        ),
        (
            "x % (y + 1) = of_nat(x % (y + 1))",
            int_rem(widen(x.clone()), widen(next.clone())),
            widen(nat_rem(x.clone(), next.clone(), qed())),
            forms(),
        ),
        (
            "x / below(y) = -of_nat(x / (y + 1))",
            int_div(widen(x.clone()), below(y.clone())),
            int_sub(integer(0), widen(nat_div(x.clone(), next.clone(), qed()))),
            forms(),
        ),
        (
            "x % below(y) = of_nat(x % (y + 1))",
            int_rem(widen(x.clone()), below(y.clone())),
            widen(nat_rem(x.clone(), next.clone(), qed())),
            forms(),
        ),
        (
            "below(x) / (y + 1) = below(x / (y + 1))",
            int_div(below(x.clone()), widen(next.clone())),
            below(nat_div(x.clone(), next.clone(), qed())),
            forms(),
        ),
        (
            "below(x) % (y + 1) = of_nat(y + 1 - (x % (y + 1) + 1))",
            int_rem(below(x.clone()), widen(next.clone())),
            widen(sub(
                next.clone(),
                plus(nat_rem(x.clone(), next.clone(), qed()), lit(1)),
            )),
            forms(),
        ),
        (
            "below(x) / below(y) = of_nat(x / (y + 1)) + 1",
            int_div(below(x.clone()), below(y.clone())),
            int_add(widen(nat_div(x.clone(), next.clone(), qed())), integer(1)),
            forms(),
        ),
        (
            "below(x) % below(y) = of_nat(y + 1 - (x % (y + 1) + 1))",
            int_rem(below(x.clone()), below(y.clone())),
            widen(sub(
                next.clone(),
                plus(nat_rem(x.clone(), next.clone(), qed()), lit(1)),
            )),
            forms(),
        ),
        (
            "shr(x, y) = of_nat(shr(x, y))",
            int_shr(widen(x.clone()), y.clone()),
            widen(nat_shr(x.clone(), y.clone())),
            forms(),
        ),
        (
            "shr(below(x), y) = below(shr(x, y))",
            int_shr(below(x.clone()), y.clone()),
            below(nat_shr(x.clone(), y.clone())),
            forms(),
        ),
        (
            "shr(i, 0) = i",
            Term::intrinsic(Intrinsic::IntShr(i.clone(), lit(0))),
            i.clone(),
            ints(),
        ),
        // `Int/of_nat` goes through a sum, a product, a floor and a shift, a sum of widened naturals narrows back to its preimage, and comparing two widened naturals is comparing them, the floor `0 <= Int/of_nat(x)` being the one `Nat` already has.
        (
            "to_int(x + y) = to_int(x) + to_int(y)",
            widen(plus(x.clone(), y.clone())),
            int_add(widen(x.clone()), widen(y.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(4))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            ],
        ),
        (
            "to_int(x * y + 3) = to_int(x) * to_int(y) + 3",
            widen(plus(mul(x.clone(), y.clone()), lit(3))),
            int_add(int_mul(widen(x.clone()), widen(y.clone())), integer(3)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(4))],
                vec![(&nat_x, lit(5)), (&nat_y, lit(6))],
            ],
        ),
        (
            "to_nat(to_int(x) + to_int(y) + 2) = x + y + 2",
            narrow(int_add(
                int_add(widen(x.clone()), widen(y.clone())),
                integer(2),
            )),
            plus(plus(x.clone(), y.clone()), lit(2)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(8))],
            ],
        ),
        (
            "0 <= to_int(x) = true",
            Term::intrinsic(Intrinsic::IntLe(integer(0), widen(x.clone()))),
            boolean(true),
            nats(),
        ),
        (
            "1 <= to_int(x) + to_int(y) + 1 = true",
            Term::intrinsic(Intrinsic::IntLe(
                integer(1),
                int_add(int_add(widen(x.clone()), widen(y.clone())), integer(1)),
            )),
            boolean(true),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(9))],
            ],
        ),
        (
            "to_int(shl(z, x)) = shl(to_int(z), x)",
            widen(Term::intrinsic(Intrinsic::NatShl(z.clone(), x.clone()))),
            Term::intrinsic(Intrinsic::IntShl(widen(z.clone()), x.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_z, lit(5))],
                vec![(&nat_x, lit(3)), (&nat_z, lit(7))],
            ],
        ),
        // `pow` by the two steps of its recursion, a floor being so many factors, each outside the next, and a left shift as the power at its count times its value.
        ("pow(x, 0) = 1", nat_pow(x.clone(), lit(0)), lit(1), nats()),
        (
            "pow(x, 1) = x * 1",
            nat_pow(x.clone(), lit(1)),
            mul(x.clone(), lit(1)),
            nats(),
        ),
        (
            "pow(x, y + 1) = x * pow(x, y)",
            nat_pow(x.clone(), plus(y.clone(), lit(1))),
            mul(x.clone(), nat_pow(x.clone(), y.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(0)), (&nat_y, lit(2))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(4))],
            ],
        ),
        (
            "pow(z, x + y + 1) = z * pow(z, x + y)",
            nat_pow(z.clone(), plus(plus(x.clone(), y.clone()), lit(1))),
            mul(z.clone(), nat_pow(z.clone(), plus(x.clone(), y.clone()))),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0)), (&nat_z, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(0)), (&nat_z, lit(5))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5)), (&nat_z, lit(3))],
            ],
        ),
        (
            "pow(0, x + 1) = 0",
            nat_pow(lit(0), plus(x.clone(), lit(1))),
            lit(0),
            nats(),
        ),
        (
            "shl(y, x) = pow(2, x) * y",
            Term::intrinsic(Intrinsic::NatShl(y.clone(), x.clone())),
            mul(nat_pow(lit(2), x.clone()), y.clone()),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(5)), (&nat_y, lit(7))],
            ],
        ),
        (
            "abs(to_int(x)) = x",
            int_abs(widen(x.clone())),
            x.clone(),
            nats(),
        ),
        // Each operation's own step on a generator, over a symbolic tail: a length counts it, a map applies its function to it, an index and a window pass it, and an append is the concatenation it is defined as. What an operation is over a concatenation whose first operand stands is a lemma of `/std`, and no row here.
        (
            "len(cons(c, b)) = len(b) + 1",
            bytes_len(cat(vec![chunk.clone(), b.clone()])),
            plus(bytes_len(b.clone()), lit(1)),
            vec![
                vec![(&bytes_base, run_bytes(&[])), (&byte_free, byte(0))],
                vec![(&bytes_base, run_bytes(&[9, 8])), (&byte_free, byte(255))],
            ],
        ),
        (
            "len(0x[0509] ++ t) = len(t) + 2",
            bytes_len(cat(vec![run_bytes(&[5, 9]), t.clone()])),
            plus(bytes_len(t.clone()), lit(2)),
            vec![
                vec![(&bytes_tail, run_bytes(&[]))],
                vec![(&bytes_tail, run_bytes(&[1, 2]))],
            ],
        ),
        (
            "append(b, c) = b ++ cons(c, 0x[])",
            Term::intrinsic(Intrinsic::bytes_append(b.clone(), c.clone())),
            cat(vec![b.clone(), chunk.clone()]),
            vec![
                vec![(&bytes_base, run_bytes(&[])), (&byte_free, byte(0))],
                vec![(&bytes_base, run_bytes(&[9, 8])), (&byte_free, byte(255))],
            ],
        ),
        (
            "len(cons(a, xs)) = len(xs) + 1",
            list_len(list_cat(vec![one_of(a.clone()), xs.clone()])),
            plus(list_len(xs.clone()), lit(1)),
            vec![
                vec![(&list_base, nat_list(&[])), (&nat_elem, lit(5))],
                vec![(&list_base, nat_list(&[1, 2])), (&nat_elem, lit(5))],
            ],
        ),
        (
            "append(xs, a) = xs ++ cons(a, [])",
            list_append(xs.clone(), a.clone()),
            list_cat(vec![xs.clone(), one_of(a.clone())]),
            vec![
                vec![(&list_base, nat_list(&[])), (&nat_elem, lit(5))],
                vec![(&list_base, nat_list(&[1, 2])), (&nat_elem, lit(5))],
            ],
        ),
        (
            "map(cons(a, xs), f) = cons(f(a), map(xs, f))",
            list_map(list_cat(vec![one_of(a.clone()), xs.clone()])),
            list_cat(vec![
                one_of(Term::apply(f.clone(), [a.clone()])),
                list_map(xs.clone()),
            ]),
            vec![
                vec![(&list_base, nat_list(&[])), (&nat_elem, lit(5))],
                vec![(&list_base, nat_list(&[1, 2])), (&nat_elem, lit(5))],
            ],
        ),
        (
            "get(cons(a, xs), e + 1) = get(xs, e)",
            list_get(
                list_cat(vec![one_of(a.clone()), xs.clone()]),
                plus(e.clone(), lit(1)),
            ),
            list_get(xs.clone(), e.clone()),
            vec![
                vec![
                    (&list_base, nat_list(&[1, 2])),
                    (&nat_elem, lit(5)),
                    (&nat_end, lit(0)),
                ],
                vec![
                    (&list_base, nat_list(&[1, 2])),
                    (&nat_elem, lit(5)),
                    (&nat_end, lit(1)),
                ],
            ],
        ),
        (
            "slice(cons(a, xs), s + 1, e) = slice(xs, s, e)",
            list_slice(
                list_cat(vec![one_of(a.clone()), xs.clone()]),
                plus(s.clone(), lit(1)),
                e.clone(),
            ),
            list_slice(xs.clone(), s.clone(), e.clone()),
            vec![
                vec![
                    (&list_base, nat_list(&[1, 2])),
                    (&nat_elem, lit(5)),
                    (&nat_start, lit(0)),
                    (&nat_end, lit(2)),
                ],
                vec![
                    (&list_base, nat_list(&[1, 2])),
                    (&nat_elem, lit(5)),
                    (&nat_start, lit(2)),
                    (&nat_end, lit(0)),
                ],
            ],
        ),
        // The left fold over the shape: a cons steps once and folds the tail from there. Ground truth is structural, as for `map`: `g` stays a free symbol, so both sides fold to the same nest of applications.
        (
            "fold([a, ..xs], z, g) = fold(xs, g(a, z), g)",
            list_fold(
                list_cat(vec![one_of(a.clone()), xs.clone()]),
                z_free.clone(),
            ),
            list_fold(
                xs.clone(),
                Term::apply(g.clone(), [a.clone(), z_free.clone()]),
            ),
            vec![
                vec![(&list_base, nat_list(&[])), (&nat_elem, lit(5))],
                vec![(&list_base, nat_list(&[1, 2])), (&nat_elem, lit(5))],
            ],
        ),
    ];

    for (label, term, reduct, samples) in cases {
        assert_eq!(
            fold(term.clone()),
            fold(reduct.clone()),
            "`{label}`: the open fold did not land on the stated reduct",
        );

        for (index, sample) in samples.iter().enumerate() {
            let close = |term: &Term| {
                let mut closed = term.clone();
                for (binder, value) in sample {
                    closed = at(closed, binder, value.clone());
                }
                closed_value(closed)
            };

            assert_eq!(
                close(&term),
                close(&reduct),
                "`{label}` changed its value at closed instantiation {index}",
            );
        }
    }
}
