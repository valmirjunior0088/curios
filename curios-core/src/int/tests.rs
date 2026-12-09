//! The signed sum normal form: what folds to one term, what cancels, and what stays where it was written.

use {super::*, curios_common::Qualifier, curios_num::Natural};

fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&crate::Free::local(u64::from(index), Some(hint)))
}

fn int(value: i32) -> Term {
    Term::intrinsic(Intrinsic::Int(Integer::from(value)))
}

fn add(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntAdd(left, right))
}

fn mul(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntMul(left, right))
}

// Like terms merge by coefficient and a subtraction is a negative coefficient, so `i + i - i` is `i` and `i - i` is the constant `0` — the group law `Nat`'s truncated subtraction cannot state.
#[test]
fn a_subtraction_cancels_through_the_coefficients() {
    let i = sym(0, "i");

    let twice_less_once = int_sum(&int_sum(&i, &i), &int_negate(&i));
    assert_eq!(twice_less_once, i, "`i + i - i` is `i`");

    let nothing = int_sum(&i, &int_negate(&i));
    assert!(int_is_zero(&nothing), "`i - i` is `0`");
}

// The constant rides last and vanishes at zero, and a literal met anywhere in a spine folds into it, so `(i + 1) + 1` and `i + 2` are one term.
#[test]
fn constants_fold_into_one_trailing_literal() {
    let i = sym(0, "i");

    let stepped = int_sum(&int_sum(&i, &int(1)), &int(1));
    assert_eq!(stepped, add(i.clone(), int(2)), "`(i + 1) + 1` is `i + 2`");

    let back = int_sum(&stepped, &int(-2));
    assert_eq!(back, i, "`i + 2 - 2` is `i`, with no trailing `0`");
}

// A monomial's factors are sorted into one order, so `i · j` and `j · i` are one term, and a literal factor is a coefficient on the left.
#[test]
fn a_product_of_symbols_has_one_factor_order() {
    let (i, j) = (sym(0, "i"), sym(1, "j"));

    let this = int_product(&i, &j);
    let that = int_product(&j, &i);
    assert_eq!(this, that, "`i · j` and `j · i` are one monomial");

    let scaled = int_product(&mul(i.clone(), int(3)), &int(2));
    assert_eq!(
        scaled,
        mul(int(6), i),
        "literal factors multiply into one left coefficient"
    );
}

// A product's factors are atoms as written: a factor at two universe instances is two factors to the reader, at every pair of levels, and whether the two are one number is the checker's conversion's to say. The product at one instance is one number with itself.
#[test]
fn a_factor_at_two_universe_instances_is_two_factors_to_the_reader() {
    let instanced = |level: u32| {
        Term::instance(
            crate::Global::Authored(Qualifier::from(["g"])),
            vec![crate::Level::constant(level)],
        )
    };
    let product = |level: u32| add(int_product(&instanced(level), &sym(1, "x")), int(1));

    assert!(int_same(&product(0), &product(0)));
    for level in 1..32 {
        assert!(
            !int_same(&product(0), &product(level)),
            "`g<0> · x + 1` and `g<{level}> · x + 1` are two numbers to the reader",
        );
    }
}

// A single monomial distributes over a sum in the fold, and a product of two symbolic sums does not — that is `int_normalize`'s to do on demand.
#[test]
fn a_product_distributes_only_past_a_single_monomial() {
    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let sum = int_sum(&j, &k);

    let distributed = int_product(&i, &sum);
    assert_eq!(
        distributed,
        int_sum(&int_product(&i, &j), &int_product(&i, &k)),
        "`i · (j + k)` is `i · j + i · k`"
    );

    let stuck = int_product(&int_sum(&i, &j), &sum);
    assert!(
        int_has_stuck_product(&stuck),
        "`(i + j) · (j + k)` stays a stuck product until a comparison asks"
    );
    assert!(int_stuck_product(&stuck) && !int_stuck_product(&distributed));
}

// Cancellation moves every term to whichever side keeps its coefficient positive, so `i + 2 · j - k` against `j` becomes `i + j` against `k`, and a pair that differs in nothing becomes `0` against `0`.
#[test]
fn cancellation_splits_the_difference_by_sign() {
    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let left = int_sum(&int_sum(&i, &int_product(&int(2), &j)), &int_negate(&k));

    let (residual_left, residual_right) =
        int_rebuild_cancelled(int_cancellation(&left, &j), &left, &j);
    assert_eq!(
        residual_left,
        int_sum(&i, &j),
        "`i + j` survives on the left"
    );
    assert_eq!(residual_right, k, "`k` crosses to the right");

    let (sum, commuted) = (int_sum(&i, &j), int_sum(&j, &i));
    let (nothing_left, nothing_right) =
        int_rebuild_cancelled(int_cancellation(&sum, &commuted), &sum, &commuted);
    assert!(int_is_zero(&nothing_left) && int_is_zero(&nothing_right));
}

// The split is taken whatever cancels, so two pairs with one difference are one pair — `0` against `j - i` and `i` against `j`, `-i` against `-j` and `j` against `i` — and a pair already split is its own split.
#[test]
fn the_split_spells_one_difference_one_way() {
    let (i, j) = (sym(0, "i"), sym(1, "j"));

    let j_less_i = int_sum(&j, &int_negate(&i));
    assert_eq!(
        int_split_by_sign(&int(0), &j_less_i),
        (i.clone(), j.clone())
    );
    assert_eq!(
        int_split_by_sign(&int_negate(&i), &int_negate(&j)),
        (j.clone(), i.clone())
    );

    let split = int_split_by_sign(&add(i.clone(), int(3)), &j);
    assert_eq!(
        int_split_by_sign(&split.0, &split.1),
        split,
        "a split pair is its own split"
    );
}

// A pair sharing no monomial and at most one nonzero constant comes back identically, not merely equivalently — the stability a stuck comparison's spelling rests on.
#[test]
fn cancellation_is_stable_when_nothing_is_shared() {
    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let left = add(i, add(j, int(3)));

    let (settled_left, settled_right) =
        int_rebuild_cancelled(int_cancellation(&left, &k), &left, &k);
    assert_eq!(settled_left, left, "the left is handed back as written");
    assert_eq!(settled_right, k, "and so is the right");
}

// The read-then-rebuild identity, as `Nat`'s form keeps it: a merged sum read back beside nothing is the very term it was.
#[test]
fn a_sum_in_normal_form_reads_back_as_itself() {
    let (i, j) = (sym(0, "i"), sym(1, "j"));
    let merged = int_sum(&add(mul(int(2), i), j), &int(3));

    assert_eq!(int_sum(&merged, &int(0)), merged);
}

// A sum one summand longer is written over the spine it extends, under the constant it moves to the end, and is the term the fold writes from nothing.
//
// Mutation-checked: with every sum written from nothing, the longer sum's spine is another node.
#[test]
fn a_sum_one_summand_longer_holds_the_sum_it_extends() {
    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let shorter = int_sum(&int_sum(&i, &mul(int(2), j.clone())), &int(5));

    let longer = int_sum(&shorter, &k);

    let Subterm::Intrinsic(Intrinsic::IntAdd(chain, _)) = &*shorter else {
        panic!("a spine under its constant: {shorter:?}");
    };
    let Subterm::Intrinsic(Intrinsic::IntAdd(extended, _)) = &*longer else {
        panic!("a spine under its constant: {longer:?}");
    };
    let Subterm::Intrinsic(Intrinsic::IntAdd(held, _)) = &**extended else {
        panic!("a spine of three summands: {longer:?}");
    };
    assert_eq!(held.identity(), chain.identity(), "the spine it extends");
    assert_eq!(
        longer,
        int_merged(Integer::from(5), vec![i, mul(int(2), j), k]),
        "the term the fold writes from nothing"
    );
}

// A sum that keeps a monomial hands back the spine it read, the node it was, under whatever coefficient the sum leaves it: a merge writes a node for the monomial and none for its factors, as `Nat`'s keeps the factor it read.
//
// Mutation-checked: with no spine kept, the monomial of each sum is another node.
#[test]
fn a_sum_hands_back_the_monomial_it_read() {
    let (i, j, k) = (sym(0, "i"), sym(1, "j"), sym(2, "k"));
    let monomial = int_product(&int_product(&i, &j), &k);

    let (_, summands) = int_terms(&int_sum(&monomial, &int(3)));
    assert_eq!(summands.len(), 1);
    assert_eq!(
        summands[0].identity(),
        monomial.identity(),
        "a sum beside a constant holds the monomial it was handed"
    );

    let doubled = int_sum(&monomial, &monomial);
    let Subterm::Intrinsic(Intrinsic::IntMul(_, spine)) = &*doubled else {
        panic!("a monomial under a coefficient");
    };
    assert_eq!(
        spine.identity(),
        monomial.identity(),
        "a merge writes a coefficient over the spine it read"
    );
}

// A product of two widened sums — what widening a product of two symbolic sums leaves, each carrier keeping it as its weak-head form — has for its preimage the product of the sums it was widened from, each factor read by its own preimage. A factor that holds an `Int` no widening reaches has none, whether it is the atom or a sum over it.
#[test]
fn a_widened_product_of_sums_is_the_preimage_of_the_product_of_theirs() {
    let (a, w, i) = (sym(0, "a"), sym(1, "w"), sym(2, "i"));
    let widened = |term: &Term| Term::intrinsic(Intrinsic::NatToInt(term.clone()));
    let sum = |first: &Term, second: &Term| add(add(widened(first), widened(second)), int(1));
    let preimage = |term: &Term| int_preimage(term).expect("a widened natural");

    assert_eq!(
        int_preimage(&mul(sum(&a, &w), sum(&w, &a))),
        Some(Nat::product_of(&[
            preimage(&sum(&a, &w)),
            preimage(&sum(&w, &a))
        ]))
    );
    assert_eq!(
        int_preimage(&mul(sum(&a, &w), add(i.clone(), int(1)))),
        None
    );
    assert_eq!(int_preimage(&mul(sum(&a, &w), i)), None);
}

// A preimage is written as the fold writes the natural. A literal over a product of two widened sums of one symbol each is distributed, as `2 * ((x + 1) * (y + 1))` is at `Nat`: its floor is the sum's, which a successor's elimination reads, and each summand a monomial over no sum. A literal over a product of two sums of two symbols each stands over the product the fold leaves stuck, as `2 * ((a + b) * (x + y))` does at `Nat`. A literal written over the first sum, or the second product distributed, is one number under a spelling the fold never leaves.
//
// Mutation-checked: with a monomial's coefficient written over its factors' product and the product kept as one summand, the first preimage is not the natural the fold writes, `Nat::same` holding the two apart; with the factors multiplied by distribution in full, the second is a sum under no literal.
#[test]
fn a_preimage_is_written_as_the_fold_writes_the_natural() {
    let (x, y, a, b) = (sym(0, "x"), sym(1, "y"), sym(2, "a"), sym(3, "b"));
    let widened = |term: &Term| Term::intrinsic(Intrinsic::NatToInt(term.clone()));
    let nat = |value: usize| Term::intrinsic(Intrinsic::Nat(Nat::new(value)));
    let sum_held = |factor: &Term| {
        matches!(
            &**factor,
            Subterm::Intrinsic(Intrinsic::Nat(_) | Intrinsic::NatAdd(..))
        )
    };

    let narrowed = int_preimage(&int_product(
        &int(2),
        &int_product(&add(widened(&x), int(1)), &add(widened(&y), int(1))),
    ))
    .expect("a combination of widened naturals");
    let folded = Nat::product(
        &nat(2),
        &Nat::product(&Nat::sum(&x, &nat(1)), &Nat::sum(&y, &nat(1))),
    );
    let (floor, inner) = Nat::decompose(&narrowed);
    assert!(Nat::same(&narrowed, &folded));
    assert_eq!(floor, Natural::from(2u32));
    assert_eq!(Nat::summands(&inner).len(), 3);
    assert!(
        Nat::summands(&inner)
            .iter()
            .all(|summand| !Nat::monomial(summand).1.iter().any(sum_held))
    );

    let narrowed = int_preimage(&int_product(
        &int(2),
        &int_product(
            &add(widened(&a), widened(&b)),
            &add(widened(&x), widened(&y)),
        ),
    ))
    .expect("a combination of widened naturals");
    let (coefficient, factor) = Nat::literal_factor(&narrowed);
    assert_eq!(coefficient, Natural::from(2u32));
    assert!(Nat::stuck_product(&factor));
}
