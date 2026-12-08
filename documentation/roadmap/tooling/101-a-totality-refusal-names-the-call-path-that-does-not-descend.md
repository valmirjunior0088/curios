# A totality refusal names the call path that does not descend

This is a wart on a critical path: whoever writes a proof by recursion, or a type a recursion computes, meets this refusal, and it names the definition reached and never the calls that go round without descending. `let spin(n: Nat) -> True => spin(n);` reads "a proof in `spin` reaches `spin`, which is not known to terminate", its caret on the call, and nothing says that `n` is handed on no smaller, or which of a group's calls compose to the circuit. A report is read to be acted on ([A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)), and the action here is changing a call of that circuit. **Its next step is stage 3, a delivery nothing holds back.**

## What is wrong today

Each refusal below was taken at `4d820abb7` on standard input.

- **A refusal at a group's turns names a definition, or nothing**, though `undescended` (`curios-analysis/src/totality/circuit.rs`) finds a group's circuit, its calls each at its place and what going round hands each parameter back, and a refusal of a position names it.
  - *A group owed descent* (`Turns::refuse_where_owed`), a member's type yielding a sort and a member withheld: `Tower(n: Nat) -> Type => Tower(n)` reads "the recursive definition `Tower` is a type position", "it does not terminate on every input".
  - *A conversion stuck on a member withheld* (`MemberNotKnownToTerminate`, `curios-elab/src/report.rs`): its note stands at the member's head, "its recursion is here; a member is read through once every call among the members descends", and names no call.

## Known

- **Agda carries each composite's call path through the closure** and reports the offending idempotent's: `terminates` is over a `CallGraph cinfo` whose matrices are augmented by a monoid of call information (`CallMatrixAug`), and its `Left` is that information ([`Agda.Termination.Termination`](https://hackage.haskell.org/package/Agda-2.6.4/docs/src/Agda.Termination.Termination.html)), printed as "Problematic calls", each at its place. It says nothing of the arguments, and its users ask why a call fails ([the agda list](https://lists.chalmers.se/pipermail/agda/2022/012873.html)).
- **Idris names the path by its functions alone**: "possibly not terminating due to recursive path Main.mult -> Main.mult -> Main.mult" ([an example](https://kiwix.lema.org/stackoverflow.com_en_all_2023-11/questions/73523536/idris-totality-check)). Idris 2 keeps the reason with the definition's totality, the path a source place a step (`PartialReason`'s `BadPath` and `RecPath`, [`Core.TT`](https://github.com/edwinb/Idris2/blob/main/src/Core/TT.idr)).
- **Lean and Isabelle print a table of calls against measures**, `<`, `≤`, `=` or `?` at each ([Recursive definitions in Lean](https://blog.lean-lang.org/blog/2024-1-11-recursive-definitions-in-lean); [`lexicographic_order.ML`](https://isabelle.in.tum.de/repos/isabelle/file/tip/src/HOL/Tools/Function/lexicographic_order.ML)): the shape of a search for a lexicographic order, where each call is weighed by one measure, and not of a circuit whose calls each descend while their composite does not.
- **Rocq names a call and what it hands in place of a smaller argument**: "Recursive call to wrong has principal argument equal to "C" instead of a subterm of "C"" ([its manual](https://rocq-prover.org/doc/v9.3/refman/using/libraries/funind.html)).

## Decided

- **The rule is unchanged, and so is the certifier's refusal**, which is read about the compiler.
- **Why a definition is not total is its record's** (`Classified::cause`, `curios-elab/src/traces.rs`): filed beside its verdict where classification reads the item as published, which still holds its positions, and stored with the unit as every other conclusion is, since what one declaration reads of another holds none. A definition that reaches another not known to terminate names the first it writes, and where; one not total on its own account names what it writes that may not return, the circuit of a group that does not descend (`undescended`) or the call of a host row that diverges. A report follows the records a step each, through another unit by that unit's record, so a step through `/std` stands in `/std`'s text. No judgment reads a cause and no verdict moves: a cause follows from the declaration's own text and the verdicts it asks already, so the trace that keeps a record keeps its cause. What the declaration under way writes, a group written in the refused position or one refused at its turns, has no record yet and is walked where its report is built (`Error::shown`, in a `Reporting`), on a budget restored for it, so a report a declaration throws away spends nothing.
- **Every route above names its path.** A line names what the circuit hands each parameter back, and a note stands at each call of it, in the order the circuit makes them, saying what the call hands each parameter of its callee, in three grades: smaller than a parameter, at most one, and of no known size. For the pair: "around the calls below no argument comes back smaller: `n` comes back at most `n`, and `m` at most `m`", then "`ping` calls `pong` here, `a` at most `m` and `b` at most `n`" and "`pong` calls `ping` here, `n` at most `b` and `m` at most `a`". A closure past its bound says that its calls compose to more paths than the check follows, and a call graded over other than its caller's parameters is noted as one the check could not read.

## Stages

Each leaves `/std` building and its tests and the compiler's passing.

3. **A group refused at its turns names it.** A group owed descent, and a conversion stuck on a member withheld. Check: `Tower`'s refusal, and the reads through `Law(Forest)` and the lone `Law(Tree)` of `curios/src/tests/concepts/recursion.rs`, pinned.

## Verification and retirement

Each refusal of the routes above names its circuit by its calls, each at its place, and what it hands each argument. The specification is retired with [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) stating what a totality refusal names.
