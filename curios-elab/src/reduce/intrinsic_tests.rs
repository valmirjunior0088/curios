//! The intrinsic fold laws over symbolic operands, and the free-monoid peel behind them.

use {
    crate::test_support::*,
    crate::*,
    curios_common::test_support::*,
    curios_core::{Build, Intrinsic, Nat, Subterm, Term},
    curios_num::{Binary, Natural},
};

fn context() -> Context<'static> {
    Context::with_default_budget(SYNTAX)
}

fn lit(n: u32) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::new(n as usize)))
}

fn succ(inner: Term) -> Term {
    Term::intrinsic(Intrinsic::Nat(Nat::Succ(Natural::from(1u32), inner)))
}

fn reduced(context: &mut Context, term: Term) -> Subterm {
    Term::unwrap_or_clone(reduce(context, term).expect("reduces"))
}

// The symbolic successor bounds the comparisons decide by their defining equations, every member alike, beside those that compare a term with itself past the floor, which stay as they stand.
#[test]
fn comparisons_decide_symbolic_successor_bounds() {
    let mut context = context();
    let symbolic = context.fresh(Some("x"));
    let x = || Term::free_var(&symbolic);

    // `succ x ≥ 1`: lt is false, ge is true; and `0 < succ x` is true.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_lt(succ(x()), lit(1)))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(false)),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_le(lit(1), succ(x())))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(true)),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_lt(lit(0), succ(x())))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(true)),
    );

    // `x < succ x` is `x <= x`, which no equation decides, and `succ x <= x` is stuck at `x`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_lt(x(), succ(x())))
        ),
        Subterm::Intrinsic(Intrinsic::nat_le(x(), x())),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_le(succ(x()), x()))
        ),
        Subterm::Intrinsic(Intrinsic::nat_le(succ(x()), x())),
    );

    // The shape a `Str` decoder needs: `eql(succ(succ x), 1) = false` (shapes differ once the shared floor is peeled).
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_eql(succ(succ(x())), lit(1)))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(false)),
    );

    // A non-strict bound decides `le` but leaves `lt` genuinely undecidable (neutral), since `2 ≤ succ(succ x)` says nothing about strictness: `2 < succ(succ x)` is `1 <= x`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_le(lit(2), succ(succ(x()))))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(true)),
    );
    assert!(matches!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_lt(lit(2), succ(succ(x()))))
        ),
        Subterm::Intrinsic(Intrinsic::NatLe(..)),
    ));
}

// Soundness gate for the distributing `Nat/mul`: on closed inputs it must still agree with the host product — the literal fold the floor distribution subsumes (`il = ir = 0`, so only the floors `sl · sr` remain).
#[test]
fn mul_agrees_with_literal_product() {
    let mut context = context();
    let samples = [0u32, 1, 2, 7, 13, 100];
    for &a in &samples {
        for &b in &samples {
            assert_eq!(
                reduced(
                    &mut context,
                    Term::intrinsic(Intrinsic::nat_mul(lit(a), lit(b)))
                ),
                Subterm::Intrinsic(Intrinsic::Nat(Nat::new((a * b) as usize))),
                "mul disagreed with the literal product on ({a}, {b})",
            );
        }
    }
}

// `Nat/mul` distributes a literal factor over a symbolic successor floor, the multiplicative twin of `NatAdd`'s floor law: `(x + 1) · c` and `x · c + c` reduce to the same normal form (either side may be the literal). Two symbolic operands have no literal factor, so the product stays neutral.
#[test]
fn mul_distributes_literal_over_symbolic_floor() {
    let mut context = context();
    let symbolic = context.fresh(Some("x"));
    let x = || Term::free_var(&symbolic);

    // `(x + 1) · 2 = x · 2 + 2`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_mul(succ(x()), lit(2)))
        ),
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_add(
                Term::intrinsic(Intrinsic::nat_mul(x(), lit(2))),
                lit(2)
            )),
        ),
    );

    // Commutative: `2 · (x + 1) = 2 · x + 2`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_mul(lit(2), succ(x())))
        ),
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_add(
                Term::intrinsic(Intrinsic::nat_mul(lit(2), x())),
                lit(2)
            )),
        ),
    );

    // No literal factor ⇒ neutral.
    assert!(matches!(
        reduced(&mut context, Term::intrinsic(Intrinsic::nat_mul(x(), x()))),
        Subterm::Intrinsic(Intrinsic::NatMul(..)),
    ));
}

// `cons(7, xs) = [7] ++ xs` over a symbolic tail `xs` — a symbolic cons `List/get` and `List/slice` decode one element at a time, like their `Bytes` twins.
fn list_cons_seven(xs: &Term) -> Term {
    Term::intrinsic(Intrinsic::list_concat(
        Term::intrinsic(Intrinsic::NatType),
        [
            Term::intrinsic(Intrinsic::List {
                element: Term::intrinsic(Intrinsic::NatType),
                items: vec![lit(7)].into(),
            }),
            xs.clone(),
        ],
    ))
}

#[test]
fn list_get_peels_symbolic_cons() {
    let mut context = context();
    let xs_binder = context.fresh(Some("xs"));
    let cons = list_cons_seven(&Term::free_var(&xs_binder));

    // `get(cons(7, xs), 0) = 7`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_get(
                Term::intrinsic(Intrinsic::NatType),
                cons.clone(),
                lit(0),
                qed(),
            ))
        ),
        Subterm::Intrinsic(Intrinsic::Nat(Nat::new(7usize))),
    );

    // `get(cons(7, xs), 1)` peels to `get(xs, 0)` — neutral over a symbolic tail.
    assert!(matches!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_get(
                Term::intrinsic(Intrinsic::NatType),
                cons,
                lit(1),
                qed(),
            ))
        ),
        Subterm::Intrinsic(Intrinsic::ListGet { .. }),
    ));
}

#[test]
fn list_slice_peels_symbolic_cons() {
    let mut context = context();
    let xs_binder = context.fresh(Some("xs"));
    let cons = list_cons_seven(&Term::free_var(&xs_binder));

    // `slice(cons(7, xs), 0, 1) = [7] ++ slice(xs, 0, 0) = [7]` — one element from the front.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_slice(
                Term::intrinsic(Intrinsic::NatType),
                cons.clone(),
                lit(0),
                lit(1),
                qed(),
            ))
        ),
        Subterm::Intrinsic(Intrinsic::List {
            element: Term::intrinsic(Intrinsic::NatType),
            items: vec![lit(7)].into()
        }),
    );

    // `slice(cons(7, xs), 1, 0) = []` — the empty-window identity, which a count decides on the length alone.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_slice(
                Term::intrinsic(Intrinsic::NatType),
                cons,
                lit(1),
                lit(0),
                qed(),
            ))
        ),
        Subterm::Intrinsic(Intrinsic::List {
            element: Term::intrinsic(Intrinsic::NatType),
            items: Vec::new().into()
        }),
    );
}

// `List/length` reduces through a symbolic cons like `Bytes/length`, to a `succ` spine instead of stalling; an append onto a list that stands is one longer by `/std`'s `List/concat/length`, and its length stays.
#[test]
fn a_lists_length_reduces_through_a_cons_and_not_past_a_standing_list() {
    let mut context = context();
    let xs_binder = context.fresh(Some("xs"));
    let xs = Term::free_var(&xs_binder);
    // `1 + len(xs)`, the shape both symbolic cases reduce to.
    let succ_len = |context: &mut Context| {
        reduced(
            context,
            Term::intrinsic(Intrinsic::nat_add(
                lit(1),
                Term::intrinsic(Intrinsic::list_len(
                    Term::intrinsic(Intrinsic::NatType),
                    xs.clone(),
                )),
            )),
        )
    };

    // Literal: `len([1, 2, 3]) = 3`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_len(
                Term::intrinsic(Intrinsic::NatType),
                Term::intrinsic(Intrinsic::List {
                    element: Term::intrinsic(Intrinsic::NatType),
                    items: vec![lit(1), lit(2), lit(3)].into()
                })
            )),
        ),
        Subterm::Intrinsic(Intrinsic::Nat(Nat::new(3usize))),
    );

    // `len(cons(7, xs)) = 1 + len(xs)`.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_len(
                Term::intrinsic(Intrinsic::NatType),
                list_cons_seven(&xs)
            ))
        ),
        succ_len(&mut context),
    );

    // `len(append(xs, 9))` is no step.
    let appended = Term::intrinsic(Intrinsic::ListAppend {
        element: Term::intrinsic(Intrinsic::NatType),
        list: xs.clone(),
        item: lit(9),
    });
    assert_ne!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::list_len(
                Term::intrinsic(Intrinsic::NatType),
                appended
            ))
        ),
        succ_len(&mut context),
    );
}

// `Bytes/eql` decides what the two fronts read: equal literals fold to `true`, a definite byte clash to `false`, and a pair no front decides stays neutral, the same symbolic value twice among them, whose reflexivity is `/std`'s `Bytes/eql/refl`.
#[test]
fn bytes_eql_decides_structurally() {
    let mut context = context();
    let x_binder = context.fresh(Some("x"));
    let y_binder = context.fresh(Some("y"));
    let bytes = |values: Vec<u8>| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(values)));
    let x = Term::free_var(&x_binder);

    // Reflexivity over a symbolic value is a lemma: `eql(x, x)` stays neutral.
    assert!(matches!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_eql(x.clone(), x.clone()))
        ),
        Subterm::Intrinsic(Intrinsic::BytesEql(..)),
    ));

    // Literal decisions: equal folds true, unequal folds false.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_eql(bytes(vec![1, 2]), bytes(vec![1, 2])))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(true)),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_eql(bytes(vec![1, 2]), bytes(vec![1, 3])))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(false)),
    );

    // A first-byte clash decides `false` even past a shared symbolic tail: `eql([1] ++ x, [2] ++ x) = false`.
    let lhs = Term::intrinsic(Intrinsic::bytes_concat([bytes(vec![1]), x.clone()]));
    let rhs = Term::intrinsic(Intrinsic::bytes_concat([bytes(vec![2]), x.clone()]));
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_eql(lhs, rhs))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(false)),
    );

    // Distinct variables are undecidable: `eql(x, y)` stays neutral.
    let y = Term::free_var(&y_binder);
    assert!(matches!(
        reduced(&mut context, Term::intrinsic(Intrinsic::bytes_eql(x, y))),
        Subterm::Intrinsic(Intrinsic::BytesEql(..)),
    ));
}

#[test]
fn bytes_reduce_through_symbolic_free_monoid_spines() {
    let mut context = context();
    let tail_binder = context.fresh(Some("tail"));
    let bytes =
        |values: &[u8]| Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(values.to_vec())));
    let tail = Term::free_var(&tail_binder);
    let cons = Term::intrinsic(Intrinsic::bytes_concat([bytes(&[1]), tail.clone()]));

    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_get(cons.clone(), lit(0), qed()))
        ),
        Subterm::Intrinsic(Intrinsic::Byte(1)),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_slice(cons.clone(), lit(0), lit(1), qed(),))
        ),
        Term::unwrap_or_clone(bytes(&[1])),
    );
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_len(cons.clone()))
        ),
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::nat_add(
                lit(1),
                Term::intrinsic(Intrinsic::bytes_len(tail.clone())),
            ))
        ),
    );

    let other_cons = Term::intrinsic(Intrinsic::bytes_concat([bytes(&[0]), tail.clone()]));
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_eql(cons, other_cons))
        ),
        Subterm::Intrinsic(Intrinsic::Bool(false)),
    );
    // The empty run before a value is read away, and one after a value that stands is an operand still.
    assert_eq!(
        reduced(
            &mut context,
            Term::intrinsic(Intrinsic::bytes_concat([
                bytes(&[]),
                tail.clone(),
                bytes(&[])
            ],))
        ),
        Term::unwrap_or_clone(Term::intrinsic(Intrinsic::bytes_concat([tail, bytes(&[])]))),
    );
}
