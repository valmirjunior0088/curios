# Grading a recursion ends in a verdict

This breaks today: a function that only diverges is refused for its budget, and one of four lines ends the compiler with a segmentation fault. [The soundness board](../../design/soundness/the-soundness-board.md) holds a stack overflow "acceptable only where it refuses", and neither program is one to refuse: [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) has a group that does not descend "classified `Unfounded` rather than rejected", one that "keeps its meaning wherever erasure retains a value". The reading of a term's size, which both checkers share, unfolds the group it is grading. That it recurses on the native stack is [a finding](000-findings.md), a fix of its own.

**Its next step is stage 2, a design, put to the user before any of it is built.**

## What is wrong today

Each answer below was taken at `de57b319a`, beside controls that answered as they should.

- **The group being graded is unfolded.** `readable`, in the same file, states that "a `rec` head is refused", since unfolding the group under analysis "can spin", and refuses a term that is the group itself. A call of the group is an application, so it is forced (`unfolded_shape`, `guard`), and forcing reduces through every operand the term demands.
  - *It ends the compiler.* Over `struct R { v: Nat }`, `let w(n: Nat) -> R => R { v = w(w(n).v).v }` ends `check` with exit status 139, and the same definition in Curios/Core ends the certifier alone so. With `w(n).v` as the field, both check it. Once the reader stands on a grown stack it is unfolded until its budget is spent, which is a refusal, and the wrong one.
  - *It spends the budget.* `pub let f(n: Nat) -> Nat => match f(n) | 0 => 0 | _ + 1 => 1 end`, which no type reads, is refused as `budget spent`. So are one that names the call first, `let x = f(n); match x | …`, one that matches on `f(n + 1)` or on `id(f(n))`, one over a `Bool` or an `Option`, and two functions that call each other where one matches on the call. So are five where the call stands under another head: a match on `f(n) == 0`, on `f(n) < n`, on `double(f(n))` or on `f(n) + n`, and a match on `f(n)` that is itself a scrutinee. The budget goes to the judgment that would classify the group, which a profile shows as `group_totality`.
  - *What is accepted.* One whose call reduces to a match on a parameter is accepted, as is one that descends, and so is a function that matches on an earlier one that only diverges: a group already classified is not unfolded.

- **The comment's measurement was taken of a rule that refuses almost nothing.** `readable` calls its refusal "measured inert — no load-bearing unfolding in the corpus has a `rec` head". A term that is the group itself is rare, so that reading says nothing of what refusing a call of the group would lose.

## Stage 2: a design for what stays folded

A bounded investigation in a scratch tree. Nothing lands from it. It ends in a design, or in the reason there is none.

- **The question.** While a group is graded, which of its calls does the reading leave folded, and where is that decided?
- **Decided in front of the reduction.** `readable` refuses a term that names a member of the group being graded anywhere in it. It is one rule in the shared reader and changes neither reducer. It reads as opaque a term that names the group where its value does not turn on it.
- **Decided in the reduction.** The reduction that grades (`force_graded`) keeps a call of the group being graded folded wherever it meets one, as it keeps one of a group not shown total. It reads more, and three reducers have to answer alike: the elaborator's, the certifier's and the closed machine.
- **What a reading that spends its budget answers.** Today the refusal is the analysis's own. The design says whether a size that could not be read is opaque instead, which shows no descent.
- **Limits.** No recursion is graded as descending that is not today: an opaque shape shows no descent. Both checkers answer alike.
- **Evidence.** The thirteen programs above, each totality `/std` publishes, and a count of the readings that change, from a prototype of each candidate.

## Stage 3: build what was approved

**Check.** `curios`'s totality rules hold each of the thirteen programs accepted and its function `Unfounded`, in both checkers, a type that reads one refused as a folded definition, and the programs accepted today still accepted. `/std` builds with every totality it publishes unchanged, or each that moves is named and argued. `readable`'s documentation states the rule that holds and no measurement.

## Not known

- Whether any recursion in `/std` or the tests is shown descending only by unfolding its own group.
- Whether a nested group, graded while the group around it is, opens a way round either candidate.
