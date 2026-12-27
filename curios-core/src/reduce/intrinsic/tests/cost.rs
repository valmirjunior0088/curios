//! What a fold is charged for what it builds, and the shifts refused before they are built at all.

use {
    crate::reduce::intrinsic::{Reducer, test_support::*},
    crate::{test_support::*, *},
    curios_num::{Binary, Integer, Natural},
};

/// A shift's result is `bits(value) + amount` wide and the amount is a *value*, so no operand size bounds it. The charge is computed from the amount and refused before `num-bigint` is asked for anything — which is the difference between a diagnostic and an allocation the process may not survive.
///
/// The two arms differ only in the shift amount, and the affordable one establishes that the refusal is about size rather than about the operation.
#[test]
fn an_oversized_shift_is_refused_before_it_is_built() {
    let shift = |amount: usize| {
        Term::intrinsic(Intrinsic::NatShl(
            lit(1),
            Term::intrinsic(Intrinsic::Nat(Nat::new(amount))),
        ))
    };

    let mut reducer = Budgeted { remaining: 1_000 };
    assert_eq!(
        reducer.reduce(shift(40)),
        Ok(Term::intrinsic(Intrinsic::Nat(Nat::new(1usize << 40_u32))))
    );

    let mut reducer = Budgeted { remaining: 1_000 };
    assert_eq!(
        reducer.reduce(shift(1 << 30)),
        Err(ReduceError::Exhausted {
            category: Category::Limbs,
            budget: 1_000,
            // The value's own width plus the amount: `1` is one bit wide, so the charge is a bit past the shift itself.
            attempted: Cost::big_number(1 + (1 << 30)).get(),
        }),
        "the refusal names the row it was refused on, and the size it was refused at"
    );
}

/// The refusal is target-independent, which a shift priced through `usize` would not be: `usize` is 32 bits on wasm32 and 64 natively, so an amount between the two would be folded on one target and left neutral on the other. Any such amount prices at 2^32 bits or more — sixty-seven million units before the value's own width — which no shippable budget affords, so both targets refuse.
///
/// The budget below is thirty times the shipped default and still refuses, which is the margin that makes "no shippable budget" a claim rather than a hope. **It is also a live regression guard**: with the charge removed, this test does not fail, it *aborts* — `memory allocation of 2305843009213693960 bytes failed`, which is what the fold does when nothing stops it.
#[test]
fn a_shift_amount_past_a_host_index_is_refused_rather_than_folded() {
    let huge = Term::intrinsic(Intrinsic::NatShl(
        lit(1),
        Term::intrinsic(Intrinsic::Nat(Nat::new(Natural::from(u64::MAX)))),
    ));

    let mut reducer = Budgeted {
        remaining: 1_000_000_000,
    };
    assert_eq!(
        reducer.reduce(huge),
        Err(ReduceError::Exhausted {
            category: Category::Limbs,
            budget: 1_000_000_000,
            attempted: Cost::big_number(u64::MAX).get(),
        })
    );
}

/// A literal count under a *symbolic* value builds the coefficient `2ᵏ` and nothing else, so that is what it is charged for, before it is built: an affordable count lands on the product, and one past the budget is refused on the same row and at the same size as the closed fold's.
#[test]
fn a_shift_coefficient_is_refused_before_it_is_built() {
    let shift = |amount: usize| {
        Term::intrinsic(Intrinsic::NatShl(
            sym(0, "x"),
            Term::intrinsic(Intrinsic::Nat(Nat::new(amount))),
        ))
    };

    let mut reducer = Budgeted { remaining: 1_000 };
    assert_eq!(
        reducer.reduce(shift(40)),
        Ok(Term::intrinsic(Intrinsic::nat_mul(
            Term::intrinsic(Intrinsic::Nat(Nat::new(1usize << 40_u32))),
            sym(0, "x"),
        )))
    );

    let mut reducer = Budgeted { remaining: 1_000 };
    assert_eq!(
        reducer.reduce(shift(1 << 30)),
        Err(ReduceError::Exhausted {
            category: Category::Limbs,
            budget: 1_000,
            attempted: Cost::big_number(1 + (1 << 30)).get(),
        })
    );
}

/// Bytes are not the only protected payload. Each subject below builds a result whose logical size its operands decide, and each is charged **at least** that size — so a carrier priced as a constant would show up here as a charge that does not cover what it built.
///
/// At least, rather than exactly: a fold pays for traversing its operands as well as for its result, and the price list is an upper bound rather than an equality. The lower bound is the half that matters, because undercharging is the direction that loses the property.
#[test]
fn every_payload_carrier_is_charged_for_at_least_what_it_builds() {
    const DIGITS: usize = 1_000;
    const ELEMENTS: usize = 32;

    let digits = Natural::parse_bytes(&vec![b'9'; DIGITS], 10).expect("a decimal numeral");
    let natural = || Term::intrinsic(Intrinsic::Nat(Nat::new(digits.clone())));
    let sum = add(natural(), natural());

    let wide = Integer::from(digits.clone());
    let product = Term::intrinsic(Intrinsic::IntMul(
        Term::intrinsic(Intrinsic::Int(wide.clone())),
        Term::intrinsic(Intrinsic::Int(wide)),
    ));

    let joined = Term::intrinsic(Intrinsic::ListConcat {
        element: nat_type(),
        operands: vec![run_of(ELEMENTS), run_of(ELEMENTS)],
    });

    // A decimal digit is a little over three and a third bits; rounding down keeps this a lower bound.
    let digit_bits = (DIGITS as u64 * 33) / 10;

    for (carrier, charge, built) in [
        ("natural", charged(sum), digit_bits / 64),
        ("integer", charged(product), digit_bits * 2 / 64),
        ("list", charged(joined), ELEMENTS as u64 * 2),
    ] {
        assert!(
            charge >= built,
            "{carrier}: charged {charge} for a result of {built} units"
        );
    }
}

/// A window over a value builds no payload — it takes a reference count on the buffer somebody else owns — so slicing a large run costs about what slicing a small one costs. This is the sharing half, the half a price list gets wrong by charging for every value it touches rather than every value it builds.
#[test]
fn a_window_charges_for_no_payload_it_did_not_build() {
    let slice = |n: usize| {
        Term::intrinsic(Intrinsic::BytesSlice {
            bytes: Term::intrinsic(Intrinsic::Bytes(Binary::from_bytes(vec![7u8; n]))),
            start: Term::intrinsic(Intrinsic::Nat(Nat::new(0usize))),
            length: Term::intrinsic(Intrinsic::Nat(Nat::new(4usize))),
            within: qed(),
        })
    };

    assert_eq!(charged(slice(8)), charged(slice(8_000)));
}

/// The literal a sum computes is charged by its operands' widths wherever the fold adds two, over a symbolic part as between two closed literals, on each carrier: two wide floors, each over a symbol, cost their sum at least the number it builds, and a wide floor added to a bare symbol, which stands as it was, costs nothing for its width.
#[test]
fn a_floor_added_over_a_symbol_is_charged_by_its_width() {
    const DIGITS: usize = 1_000;

    type Join = fn(Term, Term) -> Term;
    let int_add: Join = |left, right| Term::intrinsic(Intrinsic::IntAdd(left, right));
    let digits = Natural::parse_bytes(&vec![b'9'; DIGITS], 10).expect("a decimal numeral");
    let nat_wide = Term::intrinsic(Intrinsic::Nat(Nat::new(digits.clone())));
    let int_wide = Term::intrinsic(Intrinsic::Int(Integer::from(digits)));
    // A decimal digit is a little over three and a third bits; rounding down keeps this a lower bound.
    let limbs = (DIGITS as u64 * 33) / 10 / 64;

    // An integer's floor stands over a widened natural, whose sum with a literal is a natural's.
    let symbols: [fn(u32) -> Term; 2] = [
        |index| sym(index, "x"),
        |index| Term::intrinsic(Intrinsic::NatToInt(sym(index, "x"))),
    ];
    let carriers = [("nat", add as Join, nat_wide), ("int", int_add, int_wide)];
    for ((carrier, join, wide), symbol) in carriers.into_iter().zip(symbols) {
        let over = |index: u32| join(symbol(index), wide.clone());

        let both = charged(join(over(0), over(1))) - charged(over(0)) - charged(over(1));
        assert!(
            both >= limbs,
            "{carrier}, two floors: charged {both} for a number of {limbs} units"
        );

        let one = charged(join(over(0), symbol(1))) - charged(over(0));
        assert!(
            one < limbs,
            "{carrier}, one floor: charged {one} for a number that stands as it was"
        );
    }
}

/// A product of two sums with successors takes a step for each its first operand has, and writes the second operand's variable once a step: charged for each before one is written, so a count no program walks is refused at once, and one past a machine word leaves the product standing.
#[test]
fn a_products_steps_are_charged_for_each_copy_they_write() {
    let raised = |index: u32, by: Natural| Nat::rebuild(by, sym(index, "x"));
    let product = |count: Natural| {
        Term::intrinsic(Intrinsic::nat_mul(
            raised(1, count),
            raised(0, Natural::one()),
        ))
    };
    let copies = 64u32;
    assert!(
        charged(product(copies.into())) >= Cost::term(2).get() * u64::from(copies),
        "a copy of the variable is written for each step"
    );

    let mut reducer = Budgeted { remaining: 1_000 };
    assert!(matches!(
        reducer.reduce(product(Natural::from(1u64 << 40))),
        Err(ReduceError::Exhausted { .. })
    ));

    let past = product(Natural::from(u128::from(u64::MAX) + 1));
    assert_eq!(fold(past.clone()), past);
}

/// A product of a literal is one node however large the literal is: `1000000000 * x` takes no step where none lays a successor bare.
#[test]
fn a_product_of_a_literal_costs_nothing_past_its_operands() {
    let product = |count: u32| Term::intrinsic(Intrinsic::nat_mul(lit(count), sym(0, "x")));

    assert_eq!(fold(product(1_000_000_000)), product(1_000_000_000));
    assert_eq!(charged(product(1_000_000_000)), charged(product(2)));
}
