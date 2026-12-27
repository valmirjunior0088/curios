//! What a packed or shifted result costs, charged before the value is built.
//!
//! **An asymmetry in what two spellings cost can be earned rather than drifted into.** Two formulas that differ may each be right for its own implementation. Before unifying two prices, check whether the operations differ for a reason — where they do, the reason is the thing to remove, and unifying over it writes the accident into the budget permanently.
//!
//! Each bound is computed from operand *sizes* rather than from the result, so a fold that would allocate more than the budget allows is refused before `num-bigint` is asked for anything — the difference between a diagnostic and a process the allocator does not return from.

use crate::Cost;

/// What a closed binary fold on two big numbers may construct, charged before it runs.
///
/// Every operation charged by it has a result no wider than `left + right + 1` bits: a sum is at most one bit past the wider operand, a product is at most the two widths together, a quotient or remainder is no wider than its dividend, and a right shift or a bitwise operation is no wider than the wider operand. One conservative bound rather than six exact ones, because the price list permits overcharging and forbids the opposite — six formulas would be six chances to get the direction wrong for a saving no program would notice.
///
/// **No left shift is charged by it**: its result is as wide as its count says, which no operand's width bounds. See [`shift_bound`].
pub fn operand_bound(left: u64, right: u64) -> Cost {
    Cost::big_number(left.saturating_add(right).saturating_add(1))
}

/// What a closed shift may construct: the value's width plus the shift *amount*.
///
/// A fold whose result size is not bounded by its operands' sizes, and it is reachable from three lines of surface Curios with no loop in them — `Nat/shl(1, 400000000)` builds fifty megabytes of magnitude while a transition counter sees a single step. The charge is computed from the amount before `num-bigint` is asked for anything, so the refusal happens instead of the allocation rather than after it.
///
/// `amount` is `None` when the second operand is symbolic or does not fit a `u64`, and then this charges **nothing** — because the fold declines in exactly that case and constructs nothing to charge for. It is read as a `u64` rather than a `usize` for the reason the machine narrowings out of [`Natural`](curios_num::Natural) state: a charge that differed between the native and wasm32 targets would break the promise that a program compiling in the playground compiles at the command line.
///
/// Pricing first also keeps the two targets alike: an amount a 64-bit host could index and a 32-bit one could not prices far past any budget, so both refuse before either reaches the shift.
pub fn shift_bound(value: u64, amount: Option<u64>) -> Cost {
    match amount {
        Some(amount) => Cost::big_number(value.saturating_add(amount)),
        None => Cost::NOTHING,
    }
}
