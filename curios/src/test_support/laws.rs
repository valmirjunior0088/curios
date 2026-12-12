//! A term classed by its layers, nested or summed, which the nested-operation suites check and the bench's measurement of them sizes.

use {curios_common::fill, std::fmt::Write};

/// `L(0) = x0` and `L(k) = Int/and(L(k - 1), Int/or(xk, yk))`, against its mirror with the operands of every operation commuted, closed by `Eq/refl()`.
pub fn nested(depth: usize) -> String {
    let mut binders = String::from("x0: Int");
    let (mut left, mut right) = (String::from("x0"), String::from("x0"));
    for level in 1..=depth {
        write!(binders, ", x{level}: Int, y{level}: Int").expect("a string takes every write");
        left = format!("Int/and({left}, Int/or(x{level}, y{level}))");
        right = format!("Int/and(Int/or(y{level}, x{level}), {right})");
    }
    fill!(
        "use /std/{Int, Eq, Io}\nlet nested(${binders}) -> Eq()(${left}, ${right}) => Eq/refl();\nIo/pure(())",
        binders,
        left,
        right
    )
}

/// A sum of `summands` operations `Int/and(xk, yk)`, against the sum written in the other order with each operation commuted, closed by `Eq/refl()`: every summand is an atom of the sum and a node of its own reader's.
pub fn summed(summands: usize) -> String {
    let binders = (1..=summands)
        .map(|at| format!("x{at}: Int, y{at}: Int"))
        .collect::<Vec<_>>()
        .join(", ");
    let left = (1..=summands)
        .map(|at| format!("Int/and(x{at}, y{at})"))
        .collect::<Vec<_>>()
        .join(" + ");
    let right = (1..=summands)
        .rev()
        .map(|at| format!("Int/and(y{at}, x{at})"))
        .collect::<Vec<_>>()
        .join(" + ");
    fill!(
        "use /std/{Int, Eq, Io}\nlet summed(${binders}) -> Eq()(${left}, ${right}) => Eq/refl();\nIo/pure(())",
        binders,
        left,
        right
    )
}
