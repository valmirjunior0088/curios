use super::*;

fn sym(index: u32, hint: &'static str) -> Term {
    Term::free_var(&crate::Free::local(u64::from(index), Some(hint)))
}

fn add(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::nat_add(left, right))
}

// What the cycle rule reads: `x + 1` is a successor of `x` and `x + y + 1` of `x + y`, and of neither summand, which it is greater than by a law alone. Nothing is a successor of itself.
#[test]
fn a_number_succeeds_what_its_successors_stand_on_and_nothing_else() {
    let (x, y) = (sym(0, "x"), sym(1, "y"));
    let raised = |inner: &Term| Nat::rebuild(Natural::from(1u32), inner.clone());
    let sum = add(x.clone(), y.clone());

    assert!(Nat::succeeds(&raised(&x), &x));
    assert!(Nat::succeeds(&raised(&sum), &sum));
    assert!(!Nat::succeeds(&raised(&sum), &x));
    assert!(!Nat::succeeds(&raised(&sum), &y));
    assert!(!Nat::succeeds(&x, &x));
}
