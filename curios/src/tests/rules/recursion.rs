//! When two recursions are one. A call of a recursion names it, and two calls of two recursions are compared by opening both at one shared unknown: they are one where their bodies then agree, however each reaches them, and apart otherwise, though they compute the same of every argument.
//!
//! The rule is `documentation/design/soundness/conversion-recurrence.md`. What a recursion that does not descend stands for is [`super::group`]'s.

use {super::test_support::*, curios_elab::Error};

/// Recursions that open alike in pairs, and a proof of each pair by `refl`.
const ALIKE: &str = r#"
use /std/{Nat, Bool, List, Eq, print}

def f(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => f(j) + 2 end;
def two(m: Nat) -> Nat => m + 2;

def same(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => same(j) + 2 end;
def swapped(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => 2 + swapped(j) end;
def stepped(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => two(stepped(j)) end;
def bound(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => let r = bound(j); r + 2 end;
def across(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => f(j) + 2 end;
def alias(k: Nat) -> Nat => f(k);

pub def is_same(n: Nat) -> Eq()(f(n), same(n)) => Eq/refl();
pub def is_swapped(n: Nat) -> Eq()(f(n), swapped(n)) => Eq/refl();
pub def is_stepped(n: Nat) -> Eq()(f(n), stepped(n)) => Eq/refl();
pub def is_bound(n: Nat) -> Eq()(f(n), bound(n)) => Eq/refl();
pub def is_across(n: Nat) -> Eq()(f(n), across(n)) => Eq/refl();
pub def is_alias(n: Nat) -> Eq()(f(n), alias(n)) => Eq/refl();

pub def bare() -> Eq()(f, swapped) => Eq/refl();
pub def expanded() -> Eq()(f, (k: Nat) => f(k)) => Eq/refl();
pub def opened(n: Nat) -> Eq()(f(n + 1), f(n) + 2) => Eq/refl();
pub def arms(n: Nat) -> Eq()(f(n), match n | 0 => 0 | j + 1 => f(j) + 2 end) => Eq/refl();
pub def computed() -> Eq()(f(20), 40) => Eq/refl();

def even(k: Nat) -> Bool => match k | 0 => true | j + 1 => odd(j) end;
def odd(k: Nat) -> Bool => match k | 0 => false | j + 1 => even(j) end;
def pair(k: Nat) -> Bool => match k | 0 => true | j + 1 => single(j) end;
def single(k: Nat) -> Bool => match k | 0 => false | j + 1 => pair(j) end;

pub def twins(n: Nat) -> Eq()(even(n), pair(n)) => Eq/refl();

def size(@A: Type, xs: List(A)) -> Nat => match xs | [] => 0 | [_, ..t] => size(t) + 1 end;
def count(@A: Type, xs: List(A)) -> Nat => match xs | [] => 0 | [_, ..t] => count(t) + 1 end;

pub def sizes(@A: Type, xs: List(A)) -> Eq()(size(xs), count(xs)) => Eq/refl();
pub def longer(@A: Type, x: A, xs: List(A)) -> Eq()(size([x, ..xs]), size(xs) + 1) => Eq/refl();

def T(n: Nat) -> Type => match n | 0 => Nat | k + 1 => {Nat, T(k)} end;
def U(n: Nat) -> Type => match n | 0 => Nat | k + 1 => {Nat, U(k)} end;

pub def types(n: Nat, t: T(n)) -> U(n) => t;
pub def wider(n: Nat, t: T(n)) -> T(n + 1) => (3, t);

print("")
"#;

// Each edit takes one recursion of a pair elsewhere and leaves every other pair as it was: another answer at nought, another step, two steps a turn, no recursion at all, a parameter carried along, a recursion of two in place of one of one, the sibling in place of the member, and a type apart at its base. Several compute what the pair's other half does of every number, which only an induction shows.
#[test]
fn two_recursions_are_one_exactly_where_they_open_alike() {
    let alike = control(ALIKE, b"");
    let step = "=> same(j) + 2 end;";
    let body = "match k | 0 => 0 | j + 1 => same(j) + 2 end;";
    for (edit, within) in [
        (
            ("| 0 => 0 | j + 1 => same(j)", "| 0 => 1 | j + 1 => same(j)"),
            "/is_same",
        ),
        ((step, "=> same(j) + 3 end;"), "/is_same"),
        (
            (
                body,
                "match k | 0 => 0 | 1 => 2 | j + 2 => same(j) + 4 end;",
            ),
            "/is_same",
        ),
        ((body, "k * 2;"), "/is_same"),
        (
            (
                body,
                "carried(7, k);\ndef carried(a: Nat, k: Nat) -> Nat => match k | 0 => 0 | j + 1 => carried(a, j) + 2 end;",
            ),
            "/is_same",
        ),
        (
            (
                body,
                "match k | 0 => 0 | j + 1 => other(j) + 2 end;\ndef other(k: Nat) -> Nat => match k | 0 => 0 | j + 1 => same(j) + 2 end;",
            ),
            "/is_same",
        ),
        (
            ("Eq()(even(n), pair(n))", "Eq()(even(n), odd(n))"),
            "/twins",
        ),
        (("Eq()(f(20), 40)", "Eq()(f(20), 41)"), "/computed"),
        (
            (
                "def U(n: Nat) -> Type => match n | 0 => Nat",
                "def U(n: Nat) -> Type => match n | 0 => Bool",
            ),
            "/types",
        ),
    ] {
        alike
            .refused(&[edit])
            .by_elaborator_in(within, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Nothing opens a recursion that does not end, so two of them are two names, written alike or not. The control's end, and are one.
#[test]
fn two_recursions_that_do_not_end_are_two() {
    let ending = control(
        r#"
        use /std/{Nat, Eq, print}

        def a(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => a(k) end;
        def b(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => b(k) end;
        pub def same(n: Nat) -> Eq()(a(n), b(n)) => Eq/refl();

        print("")
        "#,
        b"",
    );
    ending
        .refused(&[
            ("k + 1 => a(k)", "_ + 1 => a(n)"),
            ("k + 1 => b(k)", "_ + 1 => b(n)"),
        ])
        .by_elaborator_in("/same", |error| matches!(error, Error::TypeMismatch { .. }));
}
