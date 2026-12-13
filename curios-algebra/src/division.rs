//! What a Euclidean division is asked for, and the two facts of one that hold of literals under any symbol: a floor's whole divisors, and a coefficient's exact quotient.
//!
//! Each is unconditional, holding for every value of every atom, which is what admits it into a fold. `(a + b) / n = a / n + b / n` is not: `1 / 2 + 1 / 2` is `0`, not `1`.

use curios_num::{Integer, Natural};

/// Which half of a Euclidean division is asked for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Half {
    Quotient,
    Remainder,
}

/// A floor split by a literal divisor into the whole divisors it carries and what is left of it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FloorSplit {
    pub whole: Natural,
    pub rest: Natural,
}

/// The floor law, the division twin of addition's: `(i + f) / n = f / n + (i + f % n) / n` and `(i + f) % n = (i + f % n) % n`, for every `i`, because `f = (f / n) · n + f % n` contributes exactly `f / n` whole divisors whatever `i` is. `None` where the floor carries no whole divisor, so the rest cannot fire the law a second time.
pub fn floor_law(floor: &Natural, divisor: &Natural) -> Option<FloorSplit> {
    (floor >= divisor).then(|| FloorSplit {
        whole: floor / divisor,
        rest: floor % divisor,
    })
}

/// The quotient of `coefficient` by a nonzero `divisor` that divides it. An exact quotient is the same whichever way a division rounds, so this reads neither sign; the remainder of such a division is zero.
pub fn signed_cofactor(coefficient: &Integer, divisor: &Integer) -> Option<Integer> {
    let remainder = coefficient.rem(divisor).ok()?;
    match remainder.is_zero() {
        true => coefficient.div(divisor).ok(),
        false => None,
    }
}
