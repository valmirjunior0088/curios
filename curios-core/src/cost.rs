//! What a construction costs, in units no target can move.
//!
//! A reduction budget that counts transitions prices a `Bool` fold and a half-megabyte concatenation the same, so nothing bounds the memory a reduction allocates. This module is the other half of that budget: the unit a construction is measured in, the formulas that measure one, and the constants those formulas are built from. Spending them is [`Reducer::spend`](crate::Reducer)'s job, and charging *before* allocating is the rule that makes the bound mean anything — a charge taken afterwards is a report, not a limit.
//!
//! # The unit
//!
//! One unit is **eight logical bytes of scalar payload, or one abstract reference slot**. A slot is one unit on every target; that is not a claim that a pointer occupies eight bytes, and no formula here consults `size_of`, an allocator's capacity, a resident-set size, or a bignum's platform-dependent limb layout.
//!
//! That independence is load-bearing rather than fastidious. `curios-js` compiles to wasm32, where `usize` and `num-bigint`'s digit width both differ from the native target, and the shipped budget promises that a program compiling in the playground compiles at the command line. Every figure here is therefore computed in `u64` regardless of host pointer width.
//!
//! Every formula takes a `u64` rather than a `usize`, including the ones whose caller has a `Vec::len()` in hand. A widening cast is safe on both targets and a narrowing one is not, and `usize` narrows on wasm32 — a charge computed through it would silently differ between the playground and the command line, which is the one thing this module exists to prevent.
//!
//! The same independence is what keeps the limit correct while a representation changes underneath it. A carrier that concatenates more cheaply spends fewer units for the same result; the unit itself, the formulas, and the budget are unaffected.
//!
//! # Saturation is refusal
//!
//! Arithmetic here saturates rather than wrapping, and a saturated [`Cost`] is refused outright instead of being compared against the budget. Saturating means the true cost is at least [`u64::MAX`] units — sixteen exabytes — which no budget affords and no allocation should be attempted for. That is what reporting an overflow as exhaustion — rather than wrapping it, truncating it, converting it unsafely to `usize`, or passing it to an allocator — comes to in code, and it is why these operations are total rather than fallible: a formula that cannot fail is a formula no caller can forget to check.
//!
//! The direction is the whole safety argument. A formula may overcharge and must never undercharge, so every rounding here is upward and every saturation lands on refusal.
//!
//! # The constants are conservative and are not layout
//!
//! The headers below are deliberately generous and are **not** claims about Rust's heap layout. What they have to be is an upper bound on the fixed cost of a thing, so that a program building a million small values is charged for a million small values rather than for the payload alone. Each is documented where it is defined, and the tests beside this module pin the formulas rather than the constants — a constant may rise without a test moving.

use std::{fmt, ops::Add};

/// What a refused charge was *for*.
///
/// Attribution without a second budget. One number still decides acceptance — `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` keeps one counter rather than independent transition and construction limits — and this says what that number was being spent on at the point it ran out, which is the difference between "your program is too big" and a diagnostic somebody can act on.
///
/// **Dominance is deliberately not promised.** This is the category of the *refused charge*, not of whatever consumed the most budget over the declaration; answering the second would need cumulative per-category accounting that has nothing to do with the refusal.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Category {
    /// A reducer transition: the loop moving once.
    Transition,
    /// Packed byte or bit payload.
    Payload,
    /// A big natural's or integer's limbs.
    Limbs,
    /// A list, vector, or argument store's retained slots.
    Slots,
    /// A term node and the children it retains.
    Reconstruction,
    /// A temporary buffer the reducer fills and drops.
    Buffer,
    /// One level of guarded reducer recursion, priced at the native frame it pushes.
    Depth,
    /// Priced construction with no more specific row.
    Construction,
}

impl fmt::Display for Category {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(match self {
            Category::Transition => "reduction steps",
            Category::Payload => "packed payload",
            Category::Limbs => "big-number limbs",
            Category::Slots => "collection slots",
            Category::Reconstruction => "term reconstruction",
            Category::Buffer => "a temporary buffer",
            Category::Depth => "recursion depth",
            Category::Construction => "construction",
        })
    }
}

/// A charge in logical units, and what it is for.
///
/// See the module documentation for the unit, and for why the arithmetic saturates instead of failing. The category rides along so a refusal can name it; it takes no part in the arithmetic beyond [`Cost::saturating_add`]'s rule for which of two survives.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Cost {
    units: u64,
    category: Category,
}

/// Units of reduction work one declaration may spend before its budget is exhausted.
///
/// **Provisional.** A transition costs one unit, a construction what it builds, and a new peak of reduction depth the native frame it takes; it is not yet set against a corpus that replays a memoized construction rather than evaluating it once.
///
/// # What it is set against
///
/// **The prelude floor**, read rather than bisected. Both checkers sample each declaration's consumption as [`BUDGET_CONSUMED`](crate::BUDGET_CONSUMED) where the budget is restored, so the prelude build's profiles carry the floor as that sample's maximum. The heaviest judgment `/std` holds spends **5 744 207 units on the elaborator** (`std_memo_census`, at `9d9d16266`) and **10 268 712 on the certifier** (`stored_prelude_measurements`, at `db098b2a5`). Thirty million keeps a margin of just under three over the certifier's, the heavier of the two.
///
/// The two floors are not comparable as a ratio: the elaborator solves metavariables, resolves witnesses and zonks where the certifier rechecks a finished term. The bench's `stored_prelude_measurements` reports the certifier's per unit.
///
/// **What a unit costs in bytes.** A logical unit is eight bytes of payload; process memory per unit runs higher, by the copies and term traffic the price list deliberately does not model.
///
/// # Two things it does not buy
///
/// **A single oversized construction is still affordable, and no default the prelude can build under would refuse it.** `Nat/shl(1, 400000000)` prices at 6 250 004 units and builds fifty megabytes; refusing it outright needs a default of six million, which the certifier's own floor is past. What the charge buys is a ceiling — the same term at a larger numeral refuses instead of taking the machine — not one low enough to call fifty megabytes unreasonable. Squeezing both ends onto one number is the one weighted limit `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` chooses, and these are its numbers.
///
/// **A `Str` literal's ceiling is this constant divided by a per-character price the closed machine sets in transitions, not frames**: on the machine, guarded depth is flat in the length, so the frame row does not enter the price. The current price and ceiling are the bench's `str_literal_cost_measurements`', and `a_str_literal_costs_transitions_rather_than_frames` holds the shape. Raising this constant raises the ceiling proportionally, and the trade it would make is the one stated above rather than anything about strings.
pub const DEFAULT_BUDGET: u64 = 30_000_000;

/// The fixed cost of a packed value or a big number: its length, its offset, and the handle to its buffer.
///
/// Four units rather than three because a `Binary` carries a buffer handle and two indices, and a charge that exactly matched the current field count would have to move whenever one is added.
const VALUE_HEADER: u64 = 4;

/// The fixed cost of a collection: its handle, its length, and its capacity.
const COLLECTION_HEADER: u64 = 4;

/// The fixed cost of a temporary buffer the reducer builds and drops. The same shape as a collection, priced separately because the price list distinguishes them and because a temporary is the row most likely to need its own constant later.
const BUFFER_HEADER: u64 = 4;

/// The fixed cost of a term node: its refcount, its cached scalars, and its discriminant, before any child slot.
///
/// One constant for every variant rather than a table. The price list says "fixed charge for its variant", and a single value at or above the largest variant satisfies that while giving nothing to forget: a new variant is priced correctly the day it is added, which a table would not be.
const TERM_NODE: u64 = 8;

impl Cost {
    /// No charge at all — the sharing case, where storage was reached again rather than built.
    pub const NOTHING: Self = Self::of(0, Category::Construction);

    /// One unit: the transition itself, which every reducer step already spends.
    pub const STEP: Self = Self::of(1, Category::Transition);

    /// One level of guarded reducer recursion, priced at the native frame it pushes.
    ///
    /// This is the row that brings *depth* inside the contract. `curios_common::recurse` grows the native stack rather than aborting, and nothing else bounds total depth, so a data-shaped walk takes real memory the transition counter never observed — one unit per level is already spent, and what this adds is a price commensurate with the stack that level takes.
    ///
    /// See `FRAME_UNITS` for the readings behind the figure and what it is of them.
    pub const FRAME: Self = Self::of(FRAME_UNITS, Category::Depth);

    const fn of(units: u64, category: Category) -> Self {
        Self { units, category }
    }

    /// A charge of exactly `units`, with no more specific row than construction.
    pub const fn units(units: u64) -> Self {
        Self::of(units, Category::Construction)
    }

    /// What this charge comes to, for a budget to subtract.
    pub const fn get(self) -> u64 {
        self.units
    }

    /// What this charge is for, for a refusal to name.
    pub const fn category(self) -> Category {
        self.category
    }

    /// Whether this charge saturated, and is therefore a refusal rather than a number.
    pub const fn is_refused(self) -> bool {
        self.units == u64::MAX
    }

    /// A packed byte string of `length` bytes: the value header, plus one unit per eight bytes, rounded up.
    pub fn packed_bytes(length: u64) -> Self {
        Self::of(VALUE_HEADER, Category::Payload)
            .saturating_add(Self::of(units_of(length, 8), Category::Payload))
    }

    /// A big natural or integer of `bits` magnitude bits: the value header, plus one unit per base-2^64 logical limb, rounded up.
    ///
    /// Logical limbs, from the magnitude's bit length, rather than whatever `num-bigint` chose for this target — which is the whole reason this takes a bit count and not a limb count.
    pub fn big_number(bits: u64) -> Self {
        Self::of(VALUE_HEADER, Category::Limbs)
            .saturating_add(Self::of(units_of(bits, 64), Category::Limbs))
    }

    /// A list, vector, or argument store of `slots` retained references: the collection header, plus one unit per slot.
    ///
    /// The elements themselves are charged separately where they are *constructed*. A vector of already-existing terms retains references and builds nothing, which is what this row prices.
    pub fn collection(slots: u64) -> Self {
        Self::of(COLLECTION_HEADER.saturating_add(slots), Category::Slots)
    }

    /// A temporary reducer buffer of `slots` logical units of payload or slots: the buffer header, plus its request.
    pub fn buffer(slots: u64) -> Self {
        Self::of(BUFFER_HEADER.saturating_add(slots), Category::Buffer)
    }

    /// A term node retaining `slots` children or scalar fields: the node's fixed charge, plus one unit per slot.
    pub fn term(slots: u64) -> Self {
        Self::of(TERM_NODE.saturating_add(slots), Category::Reconstruction)
    }

    /// A β step over `arguments` arguments: the vector of references to them, and what opening the body costs on top of it, which substitutes once a binder. Stated here, once, for every reducer that opens a body: the elaborator's, the certifier's and the closed machine.
    pub fn beta(arguments: u64) -> Self {
        Self::collection(arguments).saturating_add(Self::term(1).saturating_mul(arguments))
    }

    /// Opening a recursive group's tail over its `members`: the member vector, the vector of references over it, and the opening, one substitution pass a member. Stated once, as [`Cost::beta`] is, so one unfolding costs each reducer the same.
    pub fn unfolding(members: u64) -> Self {
        Self::collection(members)
            .saturating_mul(2)
            .saturating_add(Self::term(1).saturating_mul(members))
    }

    /// This charge and `other` together, saturating into a charge no budget affords ([`Cost::is_refused`]).
    ///
    /// **The larger contributor keeps its category**, ties to the left. A composite charge — a value plus the two temporaries building it takes — should name the row that made it expensive, and "larger of the two" is the only rule here that is both deterministic and says something. It is not a claim about what dominated the *declaration*; see [`Category`].
    pub const fn saturating_add(self, other: Self) -> Self {
        Self {
            units: self.units.saturating_add(other.units),
            category: match other.units > self.units {
                true => other.category,
                false => self.category,
            },
        }
    }

    /// This charge `factor` times over, saturating into a charge no budget affords ([`Cost::is_refused`]), keeping its own category.
    pub const fn saturating_mul(self, factor: u64) -> Self {
        Self {
            units: self.units.saturating_mul(factor),
            category: self.category,
        }
    }
}

/// `ceil(value / divisor)` in `u64`, which is where every rounding in this module happens and the one place it can be got backwards.
const fn units_of(value: u64, divisor: u64) -> u64 {
    value.div_ceil(divisor)
}

/// The native frame of one guarded reduction level, as one nominal figure, a power of two.
///
/// **Read, not guessed, and no bound on any one level.** Two readings stand behind it. On `x86_64-unknown-linux-gnu`, at `06a6f6242` and under the one optimized profile every build uses, a level's frame is one of two sizes: 4 000 bytes at two levels of every three and 17 536 at the third. On `aarch64-apple-darwin`, before the profiles were one and at a commit nobody recorded, every level of a release build read the same figure to the byte.
///
/// | Target | Bytes per level | Units |
/// | --- | --- | --- |
/// | `x86_64-unknown-linux-gnu` | 4 000, 4 000 and 17 536: 8 512 on average | 1 064 on average |
/// | `aarch64-apple-darwin` | 7 264 | 908 |
///
/// **The charge is 1024 units, near the mean of what was read and under the largest.** A charge has to be a property of the program rather than of the machine or the build that checked it — the same reason the unit is target-independent — so it is one nominal frame and neither target's. What it buys is that depth is bounded by the budget. What a depth takes in stack is its levels' own frames, which `recurse` meets by growing rather than aborting, so a level larger than its charge overflows nothing.
///
/// **It is a recipe rather than a probe, and that is a deliberate exception.** Retaking it needs a few lines of temporary instrumentation, the address of a stack local recorded where a level is entered (`Certifier::enter_level`), and leaving those in the product to keep a probe reproducible would put a measurement hook on the hottest path in the trusted base. The program is an open recursion, which nests one level a step: `count(n + D)` held to `count(n) + D` by `refl`, for `count` answering `count(k) + 1` at `k + 1`, at `D` of 100, 200, 400 and 800. A closed recursion nests none, the closed machine running it, and neither does a chain of sums, which the fold flattens. What is read is each descent between consecutive observations inside one stack segment — the span from first to last is useless, because `recurse` moves the walk onto a fresh 32 MiB segment and the addresses stop being comparable across the jump — and at every depth the descents are the two figures above and no other.
const FRAME_UNITS: u64 = 1024;

impl Default for Cost {
    fn default() -> Self {
        Self::NOTHING
    }
}

impl Add for Cost {
    type Output = Self;

    fn add(self, other: Self) -> Self {
        self.saturating_add(other)
    }
}

impl std::iter::Sum for Cost {
    fn sum<I: Iterator<Item = Self>>(iter: I) -> Self {
        iter.fold(Self::NOTHING, Self::saturating_add)
    }
}

#[cfg(test)]
mod tests;
