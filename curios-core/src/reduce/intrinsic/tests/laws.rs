//! Every peel verdict and open fold law, checked at every closed instantiation.

use {
    crate::reduce::intrinsic::test_support::*,
    crate::{
        spine::{peel_int_pair, peel_sequence, test_support::peel_nat_terms},
        *,
    },
    curios_algebra::Deduction,
    curios_num::Integer,
};

// Soundness gate for the peel's own verdicts over values: `Nat::cancel_common` decides all three, and the law behind them is otherwise argued only in code comments.
//
// Each verdict is believed by a different consumer, so each has its own obligation. A `Deduction::Equal` reaches conversion as a definitional equation, and congruence carries a false one to `False`. A `Deduction::Impossible` reaches inversion as *impossible*, which excuses an omitted arm — the vacuous-elimination route. `Deduction::Equivalent` is the one with no property stated anywhere, and it needs the strongest: the caller compares the residuals and reports *their* verdict as the original pair's, so the residuals must be equi-satisfiable with the pair they replaced, not merely implied by it. A residual pair that disagreed where the originals agreed would turn a later clash into a clash on the originals.
//
// So each verdict is checked against ground truth at every closed instantiation of its symbols, which is the only thing that can distinguish a valid equation from a plausible one. The grid reaches what cancelling *summands* newly decides rather than the successor spine alone: a commuted sum, a summand carried at multiplicity two, a floor surviving over shared summands, and two spellings of one number that share no summand syntactically.
//
// It reaches the **floorless** pairs too, which the peel's gate admits because it accepts a sum spine. Those are the pairs no `Intrinsic::Nat` carrier can express — `(x + y) + z` reduces to a bare `NatAdd`, not to a successor floor — and the reassociation among them is the equation the window-fusion bound rests on. `Deduction::Undecided` is *reachable* and carries its own case: a floorless pair sharing no summand comes back from `cancel_common` untouched, and returning it as `Equivalent` would re-enter the same congruence on the same terms forever.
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
        (
            "2·x + 1 ~ x + x + 1",
            fold(plus(scaled(2, x.clone()), lit(1))),
            fold(plus(plus(x.clone(), x.clone()), lit(1))),
        ),
        // The floorless pairs. The first is the equation window fusion's bound rests on, and the one a carrier gate would hide: both sides reduce to a bare `NatAdd`, so no `Intrinsic::Nat` ever carried them to the cancellation.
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
        // A floored side against a floorless one, which the carrier gate could not admit either: the shared summands cancel and the floor is what is left to decide on.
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
        // Nothing shared and no floor to strip: the pair comes back untouched, and declining is the only answer that terminates.
        ("x + y ~ z", fold(plus(x.clone(), y.clone())), z.clone()),
    ];

    let (mut equal, mut clash, mut carried, mut stuck) = (0, 0, 0, 0);

    for (label, left, right) in cases {
        let peel = peel_nat_terms(&left, &right).expect("a `Nat`-shaped pair");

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
                        // A declined pair claims nothing about its values, so there is nothing to check against ground truth — the obligation it carries is termination, and the count below is what holds the case in the grid.
                        Deduction::Undecided => {}
                    }
                }
            }
        }
    }

    // Every verdict above holds vacuously of a grid that reaches only one of them, and `Equivalent` is the one a shape falls to when nothing fires — so a grid that decided nothing would pass while checking nothing. This is the count that says otherwise, and it is an assertion rather than a comment because the board's own record is that inert rules are what hide defects.
    // `2·x + 1 ~ x + x + 1` is `Equal`, not `Equivalent`: the sum normal form merges like terms, so both sides *reduce* to `2·x + 1`, so the peel has nothing left to carry.
    assert_eq!(
        (equal, clash, carried, stuck),
        (4, 4, 4, 1),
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
        let peel = peel_sequence(&as_intrinsic(left), &as_intrinsic(right))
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

// The `Int` peel's verdicts over values — the signed twin of the `Nat` grid, over a group rather than a cancellative monoid: a subtraction is a negative coefficient, so the difference of two sides cancels in full and a pair whose residuals are two constants decides. The obligations are the `Nat` grid's three, held at instantiations that include a negative, since a rule sound on ℕ and wrong below zero is the defect a signed carrier can have and its unsigned twin cannot.
#[test]
fn every_int_peel_verdict_holds_at_every_closed_instantiation() {
    let (first, second, third) = (
        Free::local(0, Some("i")),
        Free::local(1, Some("j")),
        Free::local(2, Some("k")),
    );
    let (i, j, k) = (
        Term::free_var(&first),
        Term::free_var(&second),
        Term::free_var(&third),
    );
    let integer = |value: i32| Term::intrinsic(Intrinsic::Int(Integer::from(value)));
    let add = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntAdd(left, right));
    let sub = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntSub(left, right));
    let mul = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMul(left, right));

    let value_at = |term: &Term, a: i32, b: i32, c: i32| {
        let closed = at(term.clone(), &first, integer(a));
        let closed = at(closed, &second, integer(b));
        let closed = fold(at(closed, &third, integer(c)));
        closed.as_int().expect("a closed Int folds to a literal")
    };

    let cases = [
        (
            "i + j ~ j + i",
            fold(add(i.clone(), j.clone())),
            fold(add(j.clone(), i.clone())),
        ),
        (
            "i + 2 ~ i + 1",
            fold(add(i.clone(), integer(2))),
            fold(add(i.clone(), integer(1))),
        ),
        (
            "i + 1 ~ j + 1",
            fold(add(i.clone(), integer(1))),
            fold(add(j.clone(), integer(1))),
        ),
        ("i - i ~ 0", fold(sub(i.clone(), i.clone())), integer(0)),
        (
            "(i + j) - j ~ i",
            fold(sub(add(i.clone(), j.clone()), j.clone())),
            i.clone(),
        ),
        (
            "i + i ~ 2 * i",
            fold(add(i.clone(), i.clone())),
            fold(mul(integer(2), i.clone())),
        ),
        (
            "i * j ~ j * i",
            fold(mul(i.clone(), j.clone())),
            fold(mul(j.clone(), i.clone())),
        ),
        // Nothing shared and one constant: the pair comes back untouched, and declining is the only answer that terminates.
        ("i + 1 ~ k", fold(add(i.clone(), integer(1))), k.clone()),
    ];

    let (mut equal, mut clash, mut carried, mut stuck) = (0, 0, 0, 0);

    for (label, left, right) in cases {
        let peel = peel_int_pair(&as_intrinsic_int(&left), &as_intrinsic_int(&right))
            .expect("an `Int`-shaped pair");

        match &peel {
            Deduction::Equal => equal += 1,
            Deduction::Impossible => clash += 1,
            Deduction::Equivalent(_) => carried += 1,
            Deduction::Undecided => stuck += 1,
        }

        for a in [-3i32, 0, 1, 5] {
            for b in [-3i32, 0, 1, 5] {
                for c in [-3i32, 0, 5] {
                    let agree = value_at(&left, a, b, c) == value_at(&right, a, b, c);

                    match &peel {
                        Deduction::Equal => assert!(
                            agree,
                            "`{label}` was decided equal but differs at i = {a}, j = {b}, k = {c}"
                        ),
                        Deduction::Impossible => assert!(
                            !agree,
                            "`{label}` was decided impossible but holds at i = {a}, j = {b}, k = {c}"
                        ),
                        Deduction::Equivalent((residual_left, residual_right)) => assert_eq!(
                            value_at(residual_left, a, b, c) == value_at(residual_right, a, b, c),
                            agree,
                            "`{label}`'s residuals disagree with the pair they replaced at i = {a}, j = {b}, k = {c}",
                        ),
                        Deduction::Undecided => {}
                    }
                }
            }
        }
    }

    assert_eq!(
        (equal, clash, carried, stuck),
        (5, 1, 1, 1),
        "the grid stopped reaching every peel verdict",
    );
}

/// A term as the intrinsic it is, or a bare variable as the intrinsic `0 + v` the peel's gate admits — the grid's `k` is a variable, and a variable against a sum is exactly the pair the gate is for.
fn as_intrinsic_int(term: &Term) -> Intrinsic {
    match &**term {
        Subterm::Intrinsic(intrinsic) => intrinsic.clone(),
        _ => Intrinsic::IntAdd(
            term.clone(),
            Term::intrinsic(Intrinsic::Int(Integer::from(0))),
        ),
    }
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
            items: vec![element],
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
        let peel = peel_sequence(&as_intrinsic(left), &as_intrinsic(right))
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

// Soundness gate for the open-term reduction laws the code comments beside the folds assert and nothing else stated: the subtraction borrow within the floor, the literal-factor distribution of `·` on either side, the empty window `slice(b, i, 0) = 0x[]` over a symbolic base and start, the cons peels of `len`, `get`, `slice`, `map` and `fold` over a symbolic tail and symbolic bounds, and an append as the concatenation it is defined as. Each case states the law's own reduct and holds the pair to two obligations. The open fold must land on exactly that reduct — so the law demonstrably fired, and where its comment claims, which is what keeps a case from passing vacuously when a rule stops firing. And the original and the reduct must agree as values at every closed instantiation, which is what a definitional equation promises and the only thing a false one fails. Instantiations respect the operations' `/sys` preconditions (`i < len` for `get`, `s + l <= len` for `slice`), since a program outside them cannot be written.
//
// `map`'s ground truth is structural rather than numeric: the mapped function stays a free symbol, so both sides fold to element runs of identical stuck applications, and their agreement says no element was dropped, duplicated or reordered — which is the whole of what its step claims.
#[test]
fn every_open_fold_law_preserves_the_value_at_every_closed_instantiation() {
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
    let bool_p = Free::local(10, Some("p"));
    let int_i = Free::local(11, Some("i"));
    let nat_z = Free::local(12, Some("z"));
    let int_j = Free::local(14, Some("j"));
    let j = Term::free_var(&int_j);
    let int_add = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntAdd(left, right));
    let int_sub = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntSub(left, right));
    let int_mul = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMul(left, right));
    let x = Term::free_var(&nat_x);
    let z = Term::free_var(&nat_z);
    let p = Term::free_var(&bool_p);
    let i = Term::free_var(&int_i);
    let boolean = |value: bool| Term::intrinsic(Intrinsic::Bool(value));
    let integer = |value: i32| Term::intrinsic(Intrinsic::Int(Integer::from(value)));
    let bools = || {
        vec![
            vec![(&bool_p, boolean(false))],
            vec![(&bool_p, boolean(true))],
        ]
    };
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
    let nat_and = |left: Term, right: Term| Term::intrinsic(Intrinsic::NatAnd(left, right));
    let int_shr = |value: Term, count: Term| Term::intrinsic(Intrinsic::IntShr(value, count));
    let int_and = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntAnd(left, right));
    let nat_min = |left: Term, right: Term| Term::intrinsic(Intrinsic::NatMin(left, right));
    let nat_max = |left: Term, right: Term| Term::intrinsic(Intrinsic::NatMax(left, right));
    let int_min = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMin(left, right));
    let int_max = |left: Term, right: Term| Term::intrinsic(Intrinsic::IntMax(left, right));
    let int_abs = |operand: Term| Term::intrinsic(Intrinsic::IntAbs(operand));
    let pairs = || {
        vec![
            vec![(&int_i, integer(-3)), (&int_j, integer(5))],
            vec![(&int_i, integer(0)), (&int_j, integer(-1))],
            vec![(&int_i, integer(7)), (&int_j, integer(7))],
        ]
    };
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
        Term::intrinsic(Intrinsic::list_append(elem.clone(), base, element))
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
            items: vec![item],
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
            "(x + 1) - (x + 2) = 0",
            sub(plus(x.clone(), lit(1)), plus(x.clone(), lit(2))),
            lit(0),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(4))]],
        ),
        (
            "(x + y + 3) - (y + 1) = x + 2",
            sub(
                plus(plus(x.clone(), y.clone()), lit(3)),
                plus(y.clone(), lit(1)),
            ),
            plus(x.clone(), lit(2)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(1))],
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
        // The unit and annihilation laws, on either side, and the nested literal factor — the three shapes the distribution above left neutral, each of which a first `*` theorem meets.
        (
            "x * 1 = x",
            mul(x.clone(), lit(1)),
            x.clone(),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(7))]],
        ),
        (
            "1 * (x + 2) = x + 2",
            mul(lit(1), plus(x.clone(), lit(2))),
            plus(x.clone(), lit(2)),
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
        (
            "2 * (3 * x) = 6 * x",
            mul(lit(2), mul(lit(3), x.clone())),
            mul(lit(6), x.clone()),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(5))]],
        ),
        (
            "(x * 2) * 3 = 6 * x",
            mul(mul(x.clone(), lit(2)), lit(3)),
            mul(lit(6), x.clone()),
            vec![vec![(&nat_x, lit(0))], vec![(&nat_x, lit(5))]],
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
        // The steps of `Bool`'s connectives, each a match on its first operand: at a literal, the connective is its definition's arm, the second operand as written or negated.
        (
            "true && p = p",
            Term::intrinsic(Intrinsic::BoolAnd(boolean(true), p.clone())),
            p.clone(),
            bools(),
        ),
        (
            "false && p = false",
            Term::intrinsic(Intrinsic::BoolAnd(boolean(false), p.clone())),
            boolean(false),
            bools(),
        ),
        (
            "true || p = true",
            Term::intrinsic(Intrinsic::BoolOr(boolean(true), p.clone())),
            boolean(true),
            bools(),
        ),
        (
            "false || p = p",
            Term::intrinsic(Intrinsic::BoolOr(boolean(false), p.clone())),
            p.clone(),
            bools(),
        ),
        (
            "xor(true, p) = xor(p, true)",
            Term::intrinsic(Intrinsic::BoolXor(boolean(true), p.clone())),
            Term::intrinsic(Intrinsic::BoolXor(p.clone(), boolean(true))),
            bools(),
        ),
        (
            "xor(false, p) = p",
            Term::intrinsic(Intrinsic::BoolXor(boolean(false), p.clone())),
            p.clone(),
            bools(),
        ),
        (
            "true == p = p",
            Term::intrinsic(Intrinsic::BoolEql(boolean(true), p.clone())),
            p.clone(),
            bools(),
        ),
        (
            "false == p = xor(p, true)",
            Term::intrinsic(Intrinsic::BoolEql(boolean(false), p.clone())),
            Term::intrinsic(Intrinsic::BoolXor(p.clone(), boolean(true))),
            bools(),
        ),
        // The one-literal and identical-operand laws of the bitwise lattice on ℕ and of the ring `Int`, each the unit, absorber, idempotence or self-cancellation its operation has, taken after the two-literal fold declines.
        (
            "and(x, 0) = 0",
            Term::intrinsic(Intrinsic::NatAnd(x.clone(), lit(0))),
            lit(0),
            nats(),
        ),
        (
            "or(0, x) = x",
            Term::intrinsic(Intrinsic::NatOr(lit(0), x.clone())),
            x.clone(),
            nats(),
        ),
        (
            "xor(x, x) = 0",
            Term::intrinsic(Intrinsic::NatXor(x.clone(), x.clone())),
            lit(0),
            nats(),
        ),
        (
            "and(x, x) = x",
            Term::intrinsic(Intrinsic::NatAnd(x.clone(), x.clone())),
            x.clone(),
            nats(),
        ),
        (
            "shl(x, 0) = x",
            Term::intrinsic(Intrinsic::NatShl(x.clone(), lit(0))),
            x.clone(),
            nats(),
        ),
        (
            "shr(0, x) = 0",
            Term::intrinsic(Intrinsic::NatShr(lit(0), x.clone())),
            lit(0),
            nats(),
        ),
        // Divisibility: two sums whose floors differ modulo the gcd of their coefficients are unequal at every value, so `==` folds to `false` and `!=` to `true`, on `Nat` and on `Int`.
        (
            "2 * x + 1 == 2 * y = false",
            Term::intrinsic(Intrinsic::NatEql(
                plus(mul(lit(2), x.clone()), lit(1)),
                mul(lit(2), y.clone()),
            )),
            boolean(false),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(0)), (&nat_y, lit(1))],
                vec![(&nat_x, lit(1)), (&nat_y, lit(1))],
                vec![(&nat_x, lit(6)), (&nat_y, lit(7))],
            ],
        ),
        (
            "4 * x + 6 != 2 * y + 1 = true",
            Term::intrinsic(
                Intrinsic::NatEql(
                    plus(mul(lit(4), x.clone()), lit(6)),
                    plus(mul(lit(2), y.clone()), lit(1)),
                )
                .negated(),
            ),
            boolean(true),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(6)), (&nat_y, lit(1))],
            ],
        ),
        (
            "2 * i + 1 == 2 * j = false",
            Term::intrinsic(Intrinsic::IntEql(
                int_add(int_mul(integer(2), i.clone()), integer(1)),
                int_mul(integer(2), j.clone()),
            )),
            boolean(false),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(-3))],
                vec![(&int_i, integer(0)), (&int_j, integer(1))],
                vec![(&int_i, integer(5)), (&int_j, integer(-2))],
            ],
        ),
        // A left shift by a literal count is the coefficient `2ᵏ`, so it lands in the sum normal form: over a bare symbol, and over a floored one, where the product's own fold distributes it.
        (
            "shl(x, 3) = 8 * x",
            Term::intrinsic(Intrinsic::NatShl(x.clone(), lit(3))),
            mul(lit(8), x.clone()),
            nats(),
        ),
        (
            "shl(x + 1, 2) = 4 * x + 4",
            Term::intrinsic(Intrinsic::NatShl(plus(x.clone(), lit(1)), lit(2))),
            plus(mul(lit(4), x.clone()), lit(4)),
            nats(),
        ),
        (
            "shl(i, 3) = 8 * i",
            Term::intrinsic(Intrinsic::IntShl(i.clone(), lit(3))),
            int_mul(integer(8), i.clone()),
            ints(),
        ),
        (
            "i + 0 = i",
            Term::intrinsic(Intrinsic::IntAdd(i.clone(), integer(0))),
            i.clone(),
            ints(),
        ),
        (
            "0 + i = i",
            Term::intrinsic(Intrinsic::IntAdd(integer(0), i.clone())),
            i.clone(),
            ints(),
        ),
        (
            "i - 0 = i",
            Term::intrinsic(Intrinsic::IntSub(i.clone(), integer(0))),
            i.clone(),
            ints(),
        ),
        (
            "i - i = 0",
            Term::intrinsic(Intrinsic::IntSub(i.clone(), i.clone())),
            integer(0),
            ints(),
        ),
        (
            "i * 1 = i",
            Term::intrinsic(Intrinsic::IntMul(i.clone(), integer(1))),
            i.clone(),
            ints(),
        ),
        (
            "0 * i = 0",
            Term::intrinsic(Intrinsic::IntMul(integer(0), i.clone())),
            integer(0),
            ints(),
        ),
        (
            "i == i = true",
            Term::intrinsic(Intrinsic::IntEql(i.clone(), i.clone())),
            boolean(true),
            ints(),
        ),
        (
            "i != i = false",
            Term::intrinsic(Intrinsic::IntEql(i.clone(), i.clone()).negated()),
            boolean(false),
            ints(),
        ),
        // Subtraction's zero minuend and reassociation, and the division family's unconditional laws — the ones a symbolic part cannot falsify.
        ("0 - x = 0", sub(lit(0), x.clone()), lit(0), nats()),
        (
            "(x - y) - 3 = x - (y + 3)",
            sub(sub(x.clone(), y.clone()), lit(3)),
            sub(x.clone(), plus(y.clone(), lit(3))),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(9)), (&nat_y, lit(2))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(2))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(9))],
            ],
        ),
        (
            "x / 1 = x",
            Term::intrinsic(Intrinsic::NatDiv {
                dividend: x.clone(),
                divisor: lit(1),
                non_zero: qed(),
            }),
            x.clone(),
            nats(),
        ),
        (
            "x % 1 = 0",
            Term::intrinsic(Intrinsic::NatRem {
                dividend: x.clone(),
                divisor: lit(1),
                non_zero: qed(),
            }),
            lit(0),
            nats(),
        ),
        (
            "0 / (x + 1) = 0",
            Term::intrinsic(Intrinsic::NatDiv {
                dividend: lit(0),
                divisor: plus(x.clone(), lit(1)),
                non_zero: qed(),
            }),
            lit(0),
            nats(),
        ),
        (
            "(x + 1) / (x + 1) = 1",
            Term::intrinsic(Intrinsic::NatDiv {
                dividend: plus(x.clone(), lit(1)),
                divisor: plus(x.clone(), lit(1)),
                non_zero: qed(),
            }),
            lit(1),
            nats(),
        ),
        (
            "(x + 1) % (x + 1) = 0",
            Term::intrinsic(Intrinsic::NatRem {
                dividend: plus(x.clone(), lit(1)),
                divisor: plus(x.clone(), lit(1)),
                non_zero: qed(),
            }),
            lit(0),
            nats(),
        ),
        // Euclid's identity, recombined: a remainder beside the divisor times the matching quotient is the dividend — at a literal divisor, at a symbolic one whose multiple the product fold has distributed, at multiplicity two beside an unrelated summand, after the floor law has rewritten both halves, with the quotient and the remainder carrying different proofs, and over ℤ at both signs of the divisor and of the copies.
        (
            "(x / 3) * 3 + x % 3 = x",
            plus(
                mul(nat_div(x.clone(), lit(3), qed()), lit(3)),
                nat_rem(x.clone(), lit(3), qed()),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0))],
                vec![(&nat_x, lit(2))],
                vec![(&nat_x, lit(3))],
                vec![(&nat_x, lit(11))],
            ],
        ),
        (
            "x % (y + 1) + (x / (y + 1)) * (y + 1) = x",
            plus(
                nat_rem(x.clone(), plus(y.clone(), lit(1)), qed()),
                mul(
                    nat_div(x.clone(), plus(y.clone(), lit(1)), qed()),
                    plus(y.clone(), lit(1)),
                ),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
            ],
        ),
        (
            "2 * ((x / 3) * 3) + y + 2 * (x % 3) = y + 2 * x",
            plus(
                plus(
                    mul(lit(2), mul(nat_div(x.clone(), lit(3), qed()), lit(3))),
                    y.clone(),
                ),
                mul(lit(2), nat_rem(x.clone(), lit(3), qed())),
            ),
            plus(y.clone(), mul(lit(2), x.clone())),
            vec![
                vec![(&nat_x, lit(5)), (&nat_y, lit(1))],
                vec![(&nat_x, lit(9)), (&nat_y, lit(0))],
            ],
        ),
        (
            "((x + 5) / 3) * 3 + (x + 5) % 3 = x + 5",
            plus(
                mul(nat_div(plus(x.clone(), lit(5)), lit(3), qed()), lit(3)),
                nat_rem(plus(x.clone(), lit(5)), lit(3), qed()),
            ),
            plus(x.clone(), lit(5)),
            nats(),
        ),
        (
            "(x / 3) * 3 + x % 3 = x, the two proofs apart",
            plus(
                mul(nat_div(x.clone(), lit(3), qed()), lit(3)),
                nat_rem(x.clone(), lit(3), symbol(9_998, "other")),
            ),
            x.clone(),
            nats(),
        ),
        // A right shift by `k` is the quotient by `2ᵏ`, read through the division's view: the split and the floor law at a literal count, and Euclid's recombination pairing a remainder with the shift's multiple at a literal count, at a symbolic one, at `y + 1`, whose shift the fold takes in two steps and whose power to a product, and through a nest of divisions by powers of two.
        (
            "shr(4 * x + 3, 2) = x",
            nat_shr(plus(mul(lit(4), x.clone()), lit(3)), lit(2)),
            x.clone(),
            nats(),
        ),
        (
            "shr(x + 9, 2) = shr(x + 1, 2) + 2",
            nat_shr(plus(x.clone(), lit(9)), lit(2)),
            plus(nat_shr(plus(x.clone(), lit(1)), lit(2)), lit(2)),
            nats(),
        ),
        (
            "16 * shr(x, 4) + x % 16 = x",
            plus(
                mul(lit(16), nat_shr(x.clone(), lit(4))),
                nat_rem(x.clone(), lit(16), qed()),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0))],
                vec![(&nat_x, lit(15))],
                vec![(&nat_x, lit(16))],
                vec![(&nat_x, lit(37))],
            ],
        ),
        (
            "pow(2, y) * shr(x, y) + x % pow(2, y) = x",
            plus(
                mul(nat_pow(lit(2), y.clone()), nat_shr(x.clone(), y.clone())),
                nat_rem(x.clone(), nat_pow(lit(2), y.clone()), qed()),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(5)), (&nat_y, lit(1))],
                vec![(&nat_x, lit(37)), (&nat_y, lit(3))],
            ],
        ),
        (
            "pow(2, y + 1) * shr(x, y + 1) + x % pow(2, y + 1) = x",
            plus(
                mul(
                    nat_pow(lit(2), plus(y.clone(), lit(1))),
                    nat_shr(x.clone(), plus(y.clone(), lit(1))),
                ),
                nat_rem(x.clone(), nat_pow(lit(2), plus(y.clone(), lit(1))), qed()),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(1)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(37)), (&nat_y, lit(2))],
            ],
        ),
        // A mask of `k` low bits is the remainder by `2ᵏ`, read through the same view, the mask on either side: its split and floor law, and Euclid's recombination with a shift and with a quotient.
        (
            "and(4 * x + 3, 3) = 3",
            nat_and(plus(mul(lit(4), x.clone()), lit(3)), lit(3)),
            lit(3),
            nats(),
        ),
        (
            "and(15, x + 17) = and(15, x + 1)",
            nat_and(lit(15), plus(x.clone(), lit(17))),
            nat_and(lit(15), plus(x.clone(), lit(1))),
            nats(),
        ),
        (
            "16 * shr(x, 4) + and(x, 15) = x",
            plus(
                mul(lit(16), nat_shr(x.clone(), lit(4))),
                nat_and(x.clone(), lit(15)),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0))],
                vec![(&nat_x, lit(15))],
                vec![(&nat_x, lit(16))],
                vec![(&nat_x, lit(37))],
            ],
        ),
        (
            "and(7, x) + 8 * (x / 8) = x",
            plus(
                nat_and(lit(7), x.clone()),
                mul(lit(8), nat_div(x.clone(), lit(8), qed())),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(7))],
                vec![(&nat_x, lit(8))],
                vec![(&nat_x, lit(45))],
            ],
        ),
        (
            "8 * shr(x / 4, 1) + x % 8 = x",
            plus(
                mul(lit(8), nat_shr(nat_div(x.clone(), lit(4), qed()), lit(1))),
                nat_rem(x.clone(), lit(8), qed()),
            ),
            x.clone(),
            vec![
                vec![(&nat_x, lit(7))],
                vec![(&nat_x, lit(8))],
                vec![(&nat_x, lit(45))],
            ],
        ),
        (
            "(i / 3) * 3 + i % 3 = i",
            int_add(
                int_mul(int_div(i.clone(), integer(3)), integer(3)),
                int_rem(i.clone(), integer(3)),
            ),
            i.clone(),
            ints(),
        ),
        (
            "i % -3 + (i / -3) * -3 = i",
            int_add(
                int_rem(i.clone(), integer(-3)),
                int_mul(int_div(i.clone(), integer(-3)), integer(-3)),
            ),
            i.clone(),
            ints(),
        ),
        (
            "-(i % 3) - (i / 3) * 3 = -i",
            int_sub(
                int_sub(integer(0), int_rem(i.clone(), integer(3))),
                int_mul(int_div(i.clone(), integer(3)), integer(3)),
            ),
            int_sub(integer(0), i.clone()),
            ints(),
        ),
        // The laws ℤ's truncated division shares with ℕ's, each reading no sign: of zero, of the divisor itself, by a unit of either sign, and of an exact multiple whatever the signs of the coefficients and the divisor.
        (
            "0 / j = 0",
            int_div(integer(0), j.clone()),
            integer(0),
            vec![vec![(&int_j, integer(-3))], vec![(&int_j, integer(5))]],
        ),
        (
            "0 % j = 0",
            int_rem(integer(0), j.clone()),
            integer(0),
            vec![vec![(&int_j, integer(-3))], vec![(&int_j, integer(5))]],
        ),
        (
            "j / j = 1",
            int_div(j.clone(), j.clone()),
            integer(1),
            vec![vec![(&int_j, integer(-3))], vec![(&int_j, integer(5))]],
        ),
        (
            "j % j = 0",
            int_rem(j.clone(), j.clone()),
            integer(0),
            vec![vec![(&int_j, integer(-3))], vec![(&int_j, integer(5))]],
        ),
        (
            "i / 1 = i",
            int_div(i.clone(), integer(1)),
            i.clone(),
            ints(),
        ),
        (
            "i % 1 = 0",
            int_rem(i.clone(), integer(1)),
            integer(0),
            ints(),
        ),
        (
            "i / -1 = -i",
            int_div(i.clone(), integer(-1)),
            int_sub(integer(0), i.clone()),
            ints(),
        ),
        (
            "i % -1 = 0",
            int_rem(i.clone(), integer(-1)),
            integer(0),
            ints(),
        ),
        // Euclid's division keeps ℕ's laws at ℤ, at either sign of the divisor: the split of a multiple beside a constant below it, and the floor law peeling a constant's whole divisors.
        (
            "(2 * i + 1) / 2 = i",
            int_div(
                int_add(int_mul(integer(2), i.clone()), integer(1)),
                integer(2),
            ),
            i.clone(),
            ints(),
        ),
        (
            "(2 * i + 1) % 2 = +1",
            int_rem(
                int_add(int_mul(integer(2), i.clone()), integer(1)),
                integer(2),
            ),
            integer(1),
            ints(),
        ),
        (
            "(i + 5) / 2 = (i + 1) / 2 + 2",
            int_div(int_add(i.clone(), integer(5)), integer(2)),
            int_add(
                int_div(int_add(i.clone(), integer(1)), integer(2)),
                integer(2),
            ),
            ints(),
        ),
        (
            "(i + 5) / -2 = (i + 1) / -2 - 2",
            int_div(int_add(i.clone(), integer(5)), integer(-2)),
            int_add(
                int_div(int_add(i.clone(), integer(1)), integer(-2)),
                integer(-2),
            ),
            ints(),
        ),
        // A right shift and a mask at `Int` are the quotient and the remainder by a power of two, below zero too: the split, and Euclid's recombination with the mask on either side.
        (
            "shr(4 * i + 3, 2) = i",
            int_shr(int_add(int_mul(integer(4), i.clone()), integer(3)), lit(2)),
            i.clone(),
            ints(),
        ),
        (
            "and(4 * i + 3, 3) = +3",
            int_and(
                int_add(int_mul(integer(4), i.clone()), integer(3)),
                integer(3),
            ),
            integer(3),
            ints(),
        ),
        (
            "16 * shr(i, 4) + and(15, i) = i",
            int_add(
                int_mul(integer(16), int_shr(i.clone(), lit(4))),
                int_and(integer(15), i.clone()),
            ),
            i.clone(),
            vec![
                vec![(&int_i, integer(-33))],
                vec![(&int_i, integer(-1))],
                vec![(&int_i, integer(0))],
                vec![(&int_i, integer(37))],
            ],
        ),
        (
            "(i + 5) % -2 = (i + 1) % -2",
            int_rem(int_add(i.clone(), integer(5)), integer(-2)),
            int_rem(int_add(i.clone(), integer(1)), integer(-2)),
            ints(),
        ),
        (
            "(i * -6) / 2 = i * -3",
            int_div(int_mul(i.clone(), integer(-6)), integer(2)),
            int_mul(i.clone(), integer(-3)),
            ints(),
        ),
        (
            "(i * 2) / -2 = -i",
            int_div(int_mul(i.clone(), integer(2)), integer(-2)),
            int_sub(integer(0), i.clone()),
            ints(),
        ),
        (
            "(i * 4 + j * 6 + 8) / 2 = i * 2 + j * 3 + 4",
            int_div(
                int_add(
                    int_add(
                        int_mul(i.clone(), integer(4)),
                        int_mul(j.clone(), integer(6)),
                    ),
                    integer(8),
                ),
                integer(2),
            ),
            int_add(
                int_add(
                    int_mul(i.clone(), integer(2)),
                    int_mul(j.clone(), integer(3)),
                ),
                integer(4),
            ),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(0)), (&int_j, integer(-1))],
                vec![(&int_i, integer(7)), (&int_j, integer(-4))],
            ],
        ),
        (
            "(i * 4 + j * 6 + 8) % -2 = 0",
            int_rem(
                int_add(
                    int_add(
                        int_mul(i.clone(), integer(4)),
                        int_mul(j.clone(), integer(6)),
                    ),
                    integer(8),
                ),
                integer(-2),
            ),
            integer(0),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(0)), (&int_j, integer(-1))],
                vec![(&int_i, integer(7)), (&int_j, integer(-4))],
            ],
        ),
        // The bitwise lattice on ℤ's two's-complement expansion, where `-1` has every bit set: the unit of `and` and the absorber of `or`, beside the zero laws ℕ has; and the shifts' zero laws, the right shift arithmetic.
        (
            "and(i, -1) = i",
            Term::intrinsic(Intrinsic::IntAnd(i.clone(), integer(-1))),
            i.clone(),
            ints(),
        ),
        (
            "and(0, i) = 0",
            Term::intrinsic(Intrinsic::IntAnd(integer(0), i.clone())),
            integer(0),
            ints(),
        ),
        (
            "or(-1, i) = -1",
            Term::intrinsic(Intrinsic::IntOr(integer(-1), i.clone())),
            integer(-1),
            ints(),
        ),
        (
            "or(i, 0) = i",
            Term::intrinsic(Intrinsic::IntOr(i.clone(), integer(0))),
            i.clone(),
            ints(),
        ),
        (
            "and(i, i) = i",
            Term::intrinsic(Intrinsic::IntAnd(i.clone(), i.clone())),
            i.clone(),
            ints(),
        ),
        (
            "xor(i, i) = 0",
            Term::intrinsic(Intrinsic::IntXor(i.clone(), i.clone())),
            integer(0),
            ints(),
        ),
        (
            "xor(0, i) = i",
            Term::intrinsic(Intrinsic::IntXor(integer(0), i.clone())),
            i.clone(),
            ints(),
        ),
        (
            "shl(i, 0) = i",
            Term::intrinsic(Intrinsic::IntShl(i.clone(), lit(0))),
            i.clone(),
            ints(),
        ),
        (
            "shr(i, 0) = i",
            Term::intrinsic(Intrinsic::IntShr(i.clone(), lit(0))),
            i.clone(),
            ints(),
        ),
        (
            "shr(0, x) = 0",
            Term::intrinsic(Intrinsic::IntShr(integer(0), x.clone())),
            integer(0),
            nats(),
        ),
        // `Int/of_nat` as an ordered-semiring embedding: widening goes through a sum, a product and a floor; narrowing a non-negative combination of widened naturals reads its preimage back; and a comparison of two such combinations is decided by their preimages' — the floor `0 <= Int/of_nat(x)` being the one `Nat` already has.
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
            "to_int(x) <= to_int(x * y + x) = true",
            Term::intrinsic(Intrinsic::IntLe(
                widen(x.clone()),
                widen(plus(mul(x.clone(), y.clone()), x.clone())),
            )),
            boolean(true),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(3))],
            ],
        ),
        // A shift by a symbolic count: a left shift is its value times the power `pow(2, k)`, the count's literal floor peeled into the coefficient, and a right shift takes a floored count in two steps — at both carriers, and below zero for `Int`.
        (
            "shl(y, x + 1) = 2 * shl(y, x)",
            Term::intrinsic(Intrinsic::NatShl(y.clone(), plus(x.clone(), lit(1)))),
            mul(
                lit(2),
                Term::intrinsic(Intrinsic::NatShl(y.clone(), x.clone())),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(5)), (&nat_y, lit(7))],
            ],
        ),
        (
            "shl(2, x) = shl(1, x + 1)",
            Term::intrinsic(Intrinsic::NatShl(lit(2), x.clone())),
            Term::intrinsic(Intrinsic::NatShl(lit(1), plus(x.clone(), lit(1)))),
            nats(),
        ),
        // The exponent is a morphism from `(ℕ, +)` into `(ℕ, ·)`: each monomial of a count is a power of its own, a literal coefficient that power repeated, and a product of sums in the count distributed first, so a shift of a shift is the shift by the sum, on `Nat` and on `Int`, whose power is `Nat`'s widened.
        (
            "shl(1, x + y) = shl(1, x) * shl(1, y)",
            Term::intrinsic(Intrinsic::NatShl(lit(1), plus(x.clone(), y.clone()))),
            mul(
                Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
                Term::intrinsic(Intrinsic::NatShl(lit(1), y.clone())),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
            ],
        ),
        (
            "shl(1, 2 * x) = shl(1, x) * shl(1, x)",
            Term::intrinsic(Intrinsic::NatShl(lit(1), mul(lit(2), x.clone()))),
            mul(
                Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
                Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
            ),
            nats(),
        ),
        (
            "shl(shl(z, y), x) = shl(z, y + x)",
            Term::intrinsic(Intrinsic::NatShl(
                Term::intrinsic(Intrinsic::NatShl(z.clone(), y.clone())),
                x.clone(),
            )),
            Term::intrinsic(Intrinsic::NatShl(z.clone(), plus(y.clone(), x.clone()))),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0)), (&nat_z, lit(5))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(2)), (&nat_z, lit(7))],
            ],
        ),
        (
            "shl(1, x * (y + 1)) = shl(1, x * y) * shl(1, x)",
            Term::intrinsic(Intrinsic::NatShl(
                lit(1),
                mul(x.clone(), plus(y.clone(), lit(1))),
            )),
            mul(
                Term::intrinsic(Intrinsic::NatShl(lit(1), mul(x.clone(), y.clone()))),
                Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(1))],
            ],
        ),
        (
            "shl(1, (x + 1) * (y + 2)) = 4 * shl(1, x * y) * shl(1, x) * shl(1, x) * shl(1, y)",
            Term::intrinsic(Intrinsic::NatShl(
                lit(1),
                mul(plus(x.clone(), lit(1)), plus(y.clone(), lit(2))),
            )),
            mul(
                mul(
                    mul(
                        mul(
                            lit(4),
                            Term::intrinsic(Intrinsic::NatShl(lit(1), mul(x.clone(), y.clone()))),
                        ),
                        Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
                    ),
                    Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
                ),
                Term::intrinsic(Intrinsic::NatShl(lit(1), y.clone())),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(1))],
            ],
        ),
        (
            "shl(shl(i, x), y) = shl(i, x + y)",
            Term::intrinsic(Intrinsic::IntShl(
                Term::intrinsic(Intrinsic::IntShl(i.clone(), x.clone())),
                y.clone(),
            )),
            Term::intrinsic(Intrinsic::IntShl(i.clone(), plus(x.clone(), y.clone()))),
            vec![
                vec![(&int_i, integer(-3)), (&nat_x, lit(0)), (&nat_y, lit(2))],
                vec![(&int_i, integer(5)), (&nat_x, lit(3)), (&nat_y, lit(1))],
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
        // `pow`, its exponent a morphism from `(ℕ, +)` into `(ℕ, ·)` at a fixed base: a floor is so many factors, a literal base's one coefficient, a sum splits into one power to a monomial, a literal coefficient repeats its power, a product of sums in the exponent is distributed first, and a base of one answers one. A shift is read through it, `shl(1, x)` and `pow(2, x)` one atom.
        ("pow(x, 0) = 1", nat_pow(x.clone(), lit(0)), lit(1), nats()),
        (
            "pow(x, 1) = x",
            nat_pow(x.clone(), lit(1)),
            x.clone(),
            nats(),
        ),
        (
            "pow(x, 3) = x * x * x",
            nat_pow(x.clone(), lit(3)),
            mul(mul(x.clone(), x.clone()), x.clone()),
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
            "pow(2, x + 3) = 8 * pow(2, x)",
            nat_pow(lit(2), plus(x.clone(), lit(3))),
            mul(lit(8), nat_pow(lit(2), x.clone())),
            nats(),
        ),
        (
            "pow(z, x + y) = pow(z, x) * pow(z, y)",
            nat_pow(z.clone(), plus(x.clone(), y.clone())),
            mul(nat_pow(z.clone(), x.clone()), nat_pow(z.clone(), y.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0)), (&nat_z, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(0)), (&nat_z, lit(5))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5)), (&nat_z, lit(3))],
            ],
        ),
        (
            "pow(y, 2 * x) = pow(y, x) * pow(y, x)",
            nat_pow(y.clone(), mul(lit(2), x.clone())),
            mul(nat_pow(y.clone(), x.clone()), nat_pow(y.clone(), x.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(7))],
            ],
        ),
        (
            "pow(z, x * (y + 1)) = pow(z, x * y) * pow(z, x)",
            nat_pow(z.clone(), mul(x.clone(), plus(y.clone(), lit(1)))),
            mul(
                nat_pow(z.clone(), mul(x.clone(), y.clone())),
                nat_pow(z.clone(), x.clone()),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(4)), (&nat_z, lit(3))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(1)), (&nat_z, lit(5))],
            ],
        ),
        ("pow(1, x) = 1", nat_pow(lit(1), x.clone()), lit(1), nats()),
        (
            "pow(0, x + 1) = 0",
            nat_pow(lit(0), plus(x.clone(), lit(1))),
            lit(0),
            nats(),
        ),
        (
            "shl(1, x) = pow(2, x)",
            Term::intrinsic(Intrinsic::NatShl(lit(1), x.clone())),
            nat_pow(lit(2), x.clone()),
            nats(),
        ),
        (
            "shl(y, x) = y * pow(2, x)",
            Term::intrinsic(Intrinsic::NatShl(y.clone(), x.clone())),
            mul(y.clone(), nat_pow(lit(2), x.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(5)), (&nat_y, lit(7))],
            ],
        ),
        // `min` and `max` as a semilattice with a successor: an operand the comparison holds at most the other answers for both, a literal every operand carries stands outside, and a nested node is read through, on `Nat` and on `Int`, whose least constant may be below zero.
        (
            "min(x, x + y) = x",
            nat_min(x.clone(), plus(x.clone(), y.clone())),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(3))],
            ],
        ),
        (
            "max(x, x + y) = x + y",
            nat_max(x.clone(), plus(x.clone(), y.clone())),
            plus(x.clone(), y.clone()),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(3))],
            ],
        ),
        (
            "max(x, 0) = x",
            nat_max(x.clone(), lit(0)),
            x.clone(),
            nats(),
        ),
        ("min(0, x) = 0", nat_min(lit(0), x.clone()), lit(0), nats()),
        (
            "min(x + 1, y + 1) = min(x, y) + 1",
            nat_min(plus(x.clone(), lit(1)), plus(y.clone(), lit(1))),
            plus(nat_min(x.clone(), y.clone()), lit(1)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            ],
        ),
        (
            "max(x + 2, y + 3) = max(x, y + 1) + 2",
            nat_max(plus(x.clone(), lit(2)), plus(y.clone(), lit(3))),
            plus(nat_max(x.clone(), plus(y.clone(), lit(1))), lit(2)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            ],
        ),
        (
            "min(min(x, x + 1), y) = min(x, y)",
            nat_min(nat_min(x.clone(), plus(x.clone(), lit(1))), y.clone()),
            nat_min(x.clone(), y.clone()),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            ],
        ),
        (
            "min(min(x + 1, y + 1), z + 1) = min(min(x, y), z) + 1",
            nat_min(
                nat_min(plus(x.clone(), lit(1)), plus(y.clone(), lit(1))),
                plus(z.clone(), lit(1)),
            ),
            plus(nat_min(nat_min(x.clone(), y.clone()), z.clone()), lit(1)),
            vec![
                vec![(&nat_x, lit(1)), (&nat_y, lit(2)), (&nat_z, lit(3))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(0)), (&nat_z, lit(3))],
            ],
        ),
        (
            "max(x, min(x, y)) = x",
            nat_max(x.clone(), nat_min(x.clone(), y.clone())),
            x.clone(),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(2))],
            ],
        ),
        (
            "min(i + 1, j + 1) = min(i, j) + 1",
            int_min(
                int_add(i.clone(), integer(1)),
                int_add(j.clone(), integer(1)),
            ),
            int_add(int_min(i.clone(), j.clone()), integer(1)),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(7)), (&int_j, integer(-4))],
            ],
        ),
        (
            "max(i - 2, j + 3) = max(i, j + 5) - 2",
            int_max(
                int_add(i.clone(), integer(-2)),
                int_add(j.clone(), integer(3)),
            ),
            int_add(
                int_max(i.clone(), int_add(j.clone(), integer(5))),
                integer(-2),
            ),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(7)), (&int_j, integer(-4))],
            ],
        ),
        (
            "min(i, -5) = min(i + 5, 0) - 5",
            int_min(i.clone(), integer(-5)),
            int_add(
                int_min(int_add(i.clone(), integer(5)), integer(0)),
                integer(-5),
            ),
            ints(),
        ),
        (
            "max(i, i + to_int(x)) = i + to_int(x)",
            int_max(i.clone(), int_add(i.clone(), widen(x.clone()))),
            int_add(i.clone(), widen(x.clone())),
            vec![
                vec![(&int_i, integer(-3)), (&nat_x, lit(0))],
                vec![(&int_i, integer(5)), (&nat_x, lit(3))],
            ],
        ),
        // `abs` reads its operand through what no substitution undoes — a literal factor of every coefficient, a negation of all of them, a power every monomial holds — and what is left is a preimage or the stuck node over it.
        (
            "abs(0 - i) = abs(i)",
            int_abs(int_sub(integer(0), i.clone())),
            int_abs(i.clone()),
            ints(),
        ),
        (
            "abs(8 * i) = 8 * abs(i)",
            int_abs(int_mul(integer(8), i.clone())),
            mul(lit(8), int_abs(i.clone())),
            ints(),
        ),
        (
            "abs(-8 * i) = 8 * abs(i)",
            int_abs(int_mul(integer(-8), i.clone())),
            mul(lit(8), int_abs(i.clone())),
            ints(),
        ),
        (
            "abs(2 * i - 2 * j) = 2 * abs(i - j)",
            int_abs(int_sub(
                int_mul(integer(2), i.clone()),
                int_mul(integer(2), j.clone()),
            )),
            mul(lit(2), int_abs(int_sub(i.clone(), j.clone()))),
            pairs(),
        ),
        (
            "abs(-4 * i - 6 * j - 2) = 2 * abs(2 * i + 3 * j + 1)",
            int_abs(int_sub(
                int_sub(
                    int_mul(integer(-4), i.clone()),
                    int_mul(integer(6), j.clone()),
                ),
                integer(2),
            )),
            mul(
                lit(2),
                int_abs(int_add(
                    int_add(
                        int_mul(integer(2), i.clone()),
                        int_mul(integer(3), j.clone()),
                    ),
                    integer(1),
                )),
            ),
            pairs(),
        ),
        (
            "abs(to_int(x)) = x",
            int_abs(widen(x.clone())),
            x.clone(),
            nats(),
        ),
        (
            "abs(0 - to_int(x) - 1) = x + 1",
            int_abs(int_sub(int_sub(integer(0), widen(x.clone())), integer(1))),
            plus(x.clone(), lit(1)),
            nats(),
        ),
        (
            "abs(shl(i, x)) = shl(abs(i), x)",
            int_abs(Term::intrinsic(Intrinsic::IntShl(i.clone(), x.clone()))),
            Term::intrinsic(Intrinsic::NatShl(int_abs(i.clone()), x.clone())),
            vec![
                vec![(&int_i, integer(-3)), (&nat_x, lit(0))],
                vec![(&int_i, integer(5)), (&nat_x, lit(3))],
            ],
        ),
        // A magnitude widened back is its operand as the fold read it, its monomials in the order of their ranks, where the operand as it is written holds them in the order it was written in: one sum under two spellings wherever the two orders differ. So the law is stated as their difference, which the fold cancels whichever order either holds.
        (
            "to_int(abs(to_int(x) - to_int(x - y))) - (to_int(x) - to_int(x - y)) = 0",
            int_sub(
                widen(int_abs(int_sub(
                    widen(x.clone()),
                    widen(sub(x.clone(), y.clone())),
                ))),
                int_sub(widen(x.clone()), widen(sub(x.clone(), y.clone()))),
            ),
            integer(0),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(1))],
            ],
        ),
        (
            "shr(y, x + 1) = shr(shr(y, x), 1)",
            Term::intrinsic(Intrinsic::NatShr(y.clone(), plus(x.clone(), lit(1)))),
            Term::intrinsic(Intrinsic::NatShr(
                Term::intrinsic(Intrinsic::NatShr(y.clone(), x.clone())),
                lit(1),
            )),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(9))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(29))],
            ],
        ),
        (
            "shl(i, x + 2) = 4 * shl(i, x)",
            Term::intrinsic(Intrinsic::IntShl(i.clone(), plus(x.clone(), lit(2)))),
            int_mul(
                integer(4),
                Term::intrinsic(Intrinsic::IntShl(i.clone(), x.clone())),
            ),
            vec![
                vec![(&int_i, integer(-3)), (&nat_x, lit(0))],
                vec![(&int_i, integer(5)), (&nat_x, lit(3))],
            ],
        ),
        (
            "shr(i, x + 1) = shr(shr(i, x), 1)",
            Term::intrinsic(Intrinsic::IntShr(i.clone(), plus(x.clone(), lit(1)))),
            Term::intrinsic(Intrinsic::IntShr(
                Term::intrinsic(Intrinsic::IntShr(i.clone(), x.clone())),
                lit(1),
            )),
            vec![
                vec![(&int_i, integer(-7)), (&nat_x, lit(0))],
                vec![(&int_i, integer(-29)), (&nat_x, lit(2))],
                vec![(&int_i, integer(13)), (&nat_x, lit(1))],
            ],
        ),
        (
            "(i / (j * j + 1)) * (j * j + 1) + i % (j * j + 1) = i",
            int_add(
                int_mul(
                    int_div(
                        i.clone(),
                        int_add(int_mul(j.clone(), j.clone()), integer(1)),
                    ),
                    int_add(int_mul(j.clone(), j.clone()), integer(1)),
                ),
                int_rem(
                    i.clone(),
                    int_add(int_mul(j.clone(), j.clone()), integer(1)),
                ),
            ),
            i.clone(),
            vec![
                vec![(&int_i, integer(-7)), (&int_j, integer(2))],
                vec![(&int_i, integer(9)), (&int_j, integer(0))],
                vec![(&int_i, integer(4)), (&int_j, integer(-3))],
            ],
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
        // The signed sum normal form: a subtraction is a negative coefficient, so a difference cancels in full, a constant folds to one trailing literal, and a single monomial distributes over a sum.
        (
            "i - i = 0",
            int_sub(i.clone(), i.clone()),
            integer(0),
            ints(),
        ),
        (
            "(i + 1) - 1 = i",
            int_sub(int_add(i.clone(), integer(1)), integer(1)),
            i.clone(),
            ints(),
        ),
        (
            "(i + j) - j = i",
            int_sub(int_add(i.clone(), j.clone()), j.clone()),
            i.clone(),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(0)), (&int_j, integer(-1))],
            ],
        ),
        (
            "i - (i + 1) = -1",
            int_sub(i.clone(), int_add(i.clone(), integer(1))),
            integer(-1),
            ints(),
        ),
        (
            "i * (j + 1) = i * j + i",
            int_mul(i.clone(), int_add(j.clone(), integer(1))),
            int_add(int_mul(i.clone(), j.clone()), i.clone()),
            vec![
                vec![(&int_i, integer(-3)), (&int_j, integer(5))],
                vec![(&int_i, integer(2)), (&int_j, integer(-7))],
            ],
        ),
        (
            "0 - i = -1 * i",
            int_sub(integer(0), i.clone()),
            int_mul(integer(-1), i.clone()),
            ints(),
        ),
        // The sum normal form as a linear combination: like terms merge by coefficient, and a literal distributes over a symbolic sum.
        (
            "x + x = 2 * x",
            plus(x.clone(), x.clone()),
            mul(lit(2), x.clone()),
            nats(),
        ),
        (
            "2 * x + 3 * x = 5 * x",
            plus(mul(lit(2), x.clone()), mul(lit(3), x.clone())),
            mul(lit(5), x.clone()),
            nats(),
        ),
        (
            "(x + y) * 2 = 2 * x + 2 * y",
            mul(plus(x.clone(), y.clone()), lit(2)),
            plus(mul(lit(2), x.clone()), mul(lit(2), y.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(1))],
            ],
        ),
        (
            "(x + y + 1) + (x + 2) = 2 * x + y + 3",
            plus(
                plus(plus(x.clone(), y.clone()), lit(1)),
                plus(x.clone(), lit(2)),
            ),
            plus(plus(mul(lit(2), x.clone()), y.clone()), lit(3)),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
                vec![(&nat_x, lit(7)), (&nat_y, lit(1))],
            ],
        ),
        // Monomials: a product of symbols has one factor order, a product spine flattens, and a symbolic factor distributes over a symbolic sum.
        (
            "x * y = y * x",
            mul(x.clone(), y.clone()),
            mul(y.clone(), x.clone()),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(3))],
                vec![(&nat_x, lit(2)), (&nat_y, lit(5))],
            ],
        ),
        (
            "(x * y) * z = x * (y * z)",
            mul(mul(x.clone(), y.clone()), z.clone()),
            mul(x.clone(), mul(y.clone(), z.clone())),
            vec![
                vec![(&nat_x, lit(1)), (&nat_y, lit(2)), (&nat_z, lit(3))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(0)), (&nat_z, lit(3))],
            ],
        ),
        (
            "x * (y + z) = x * y + x * z",
            mul(x.clone(), plus(y.clone(), z.clone())),
            plus(mul(x.clone(), y.clone()), mul(x.clone(), z.clone())),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(2)), (&nat_z, lit(3))],
                vec![(&nat_x, lit(4)), (&nat_y, lit(5)), (&nat_z, lit(6))],
            ],
        ),
        (
            "(x + 1) * (y + 2) = x * y + 2 * x + y + 2",
            mul(plus(x.clone(), lit(1)), plus(y.clone(), lit(2))),
            plus(
                plus(
                    plus(mul(x.clone(), y.clone()), mul(lit(2), x.clone())),
                    y.clone(),
                ),
                lit(2),
            ),
            vec![
                vec![(&nat_x, lit(0)), (&nat_y, lit(0))],
                vec![(&nat_x, lit(3)), (&nat_y, lit(7))],
            ],
        ),
    ];

    for (label, term, reduct, samples) in cases {
        assert_eq!(
            fold(term.clone()),
            fold(reduct.clone()),
            "`{label}`: the open fold did not land on the law's stated reduct",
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
