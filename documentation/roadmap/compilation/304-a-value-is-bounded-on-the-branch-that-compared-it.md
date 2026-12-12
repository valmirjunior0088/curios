# A value is bounded on the branch that compared it

**Not refined yet, and not designed.** The representation analysis reads what a natural lies below off the operation that made it, and nothing off a comparison the program branches on, so a value a branch has just bounded is held as a reference. No program met pays for it, so this is an idea kept and no priority (decided by the user on 2026-12-12). What follows is what the tree shows, and no part of a design.

**It waits on a consumer**, a program whose time is that reference's, and none is known. Its refinement is a bounded investigation: which edges and which comparisons a rule of the bound's lattice reads. It ends in that rule, stated in [`curios-cps`'s README](../../../curios-cps/README.md) with its stages, or in the reason a branch bounds nothing.

## What is missing

A `Nat` is a reference, an i31 or a boxed magnitude, and its arithmetic rides a machine word only where what it lies below is known (`curios-cps/src/represent.rs`): an operation's result lies below what its operands' bounds give (`Intrinsic::result_bound`, `curios-cps/src/intrinsic.rs`), a literal below its own value, and a join, a continuation's parameter, below what every argument reaching it lies below. No rule reads the comparison a `switch` branches on, so a value handed along only where `v <= 1000` held lies below what `v` does everywhere.

`/std`'s `min` and `max`, at `Nat` and at `Int`, are each a match on `a <= b`. Over the code this specification was filed at, a loop whose step is `Nat/min(acc + m, 1000) * 3`, asked by `wonder --stage cps-optm -` and `wonder --stage wasm -`:

- **The clamp is written in place as a branch**: `let c = Nat/le(v, 1000); switch c | 0 => k(1000) | 1 => k(v)`, `v` being the sum.
- **Its join is unbounded.** `k`'s parameter takes `1000`, below its own value, and `v`, a sum of two unbounded operands and so below nothing, though `v` reaches `k` only on the branch where the comparison held.
- **So the product is a reference's.** `k`'s parameter is declared a reference, and `* 3` tests it for an i31, multiplies wide, tests the result's range and boxes it, beside a call of `$big/mul`, where a word's product is an `i64.mul` and its wrap.

The same clamp written by hand, `match acc + m <= 1000 | true => acc + m | false => 1000 end`, is emitted as `/std`'s is, and a guard whose body computes on what it compared, `match acc + m < 1000 | true => (acc + m) * 3 | false => m end`, multiplies a reference too: each module holds the call of `$big/mul` that the step over `(acc + m) % 1001 * 3` does not.

## What is written in its place

Nothing writes a clamp whose result rides a word. A remainder by a literal and a conjunction with one lie within the literal (`result_bound`), and neither is a clamp.

## What is known

- **Who calls them.** `/std` calls `min` or `max` at `Nat` or at `Int` 21 times in 12 files outside their four subjects and its tests; five are `min` at `Nat`, none against a literal and one against a sequence's length (`http/Server.crs`). No program of `programs/` calls one.
- **A clamp and a guard are one shape here.** `/std`'s `min` and `max` reach the optimizer as the branch any program writes, no operation of a representation standing for one, so a rule that bounds one bounds a guard.

## Open

- **Which edges.** An argument handed along in the arm itself, as a `min` or a `max` written in place is, or every use the arm dominates, as a guard's body is.
- **Which comparisons.** One against a literal or against any bounded value, and `<`'s and `==`'s forms beside `<=`'s.
- **Whether a declared `Int` pays it.** [An integer is a family declared over the naturals](../arithmetic/107-an-integer-is-a-family-declared-over-the-naturals.md) makes each operation of `Int` a definition by cases, and what reaches this analysis of one is not read.

## Retirement

This file is deleted once a decision states the rule and it has landed, or once one states why a branch bounds nothing.
