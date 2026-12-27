# A refusal that rests on a definition not known to terminate gives one account of it

**A bug.** What a program is told of a definition that is not known to terminate depends on which refusal met it. A recursion refused for answering a type of which no value is found is told of its circuit, with a note at each call (`no_value`, `curios-pipeline/src/compile.rs`); a comparison stuck on a member of a group still being elaborated is told of the member and its circuit (`Error::MemberNotKnownToTerminate`); a mismatch of a type that stands on one is told in a line of its own that the definition `is kept folded`; and a bound no proof discharged is told a value it fails at. The last two find the definition, and why it does not descend, by a search of their own (`curios-elab/src/report.rs`), which stops and words itself apart from the others: a bound names a value where its term stands for nothing.

**Its next step is a delivery**, stage 2, over `report.rs` and `error/display.rs`. Stage 1 was of the steps to a loop from the proof or the type that reached it, which no refusal lists any longer: a proof or a type may name a loop ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)).

## What is wrong today

**A refusal that rests on a member not known to terminate does not say so.** With `let h(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => List/get([1, 2, 3], g(0)) end` and `g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end` after it, `g` and `h` do not descend, so `g(0)` stands for nothing in `h`'s body; the report says the bound `Holds(g(0) < List/length(@Nat, [1, 2, 3]))` was not discharged and that `it fails at g(0) = 3`, where `g(0)` reads as `0` to whoever wrote it. With `need(g(0), True/qed())` in the call's place, `need(n: Nat, p: Holds(n == 0)) -> Nat`, it is a type mismatch between `True` and `match g(0) == 0 | true => True | false => /std/Bool/False end`. The report that names the cause exists, `read through a member not known to terminate`, and reaches neither: `read_through_withheld` (`report.rs`) looks for the member at a side's `blocker` (`curios-analysis/src/totality.rs`), which stops at the comparison `g(0) == 0` as at any operation of Core, and the bound's refusal (`Error::UndischargedBound`) never asks.

**A refusal that rests on a definition holding a goal says so only at a side's head.** With `let held(n: Nat) -> Nat => ?;`, a call that needs `held(a) < 3` is told "undischarged bound", and not that `held` is read as a name bound to nothing while its goal stands, as a mismatch that stops at such a name is told (`unfilled`, `curios-elab/src/report.rs`); a mismatch holding the name among an operation's operands is not told either. The definition is known to terminate or not regardless, so this is no part of the account, and it is met by the same look through a stuck operation's operands.

**A line blames a definition the type does not wait on.** Seen with the compiler built from `2b3d0a3bf` and erasure's change after it: over `pub concept Held(S: Type): pub Type { On(Type) -> Type, run(S) -> Io(Nat) }`, `let spin(n: Nat) -> Io(Nat) => spin(n);` and `satisfy Held(Nat) { On(A) => A, run(n) => spin(n) }`, a `Str` given where `Held/On(@Nat, Nat)` is wanted is refused, rightly, "`Str` and `Nat` differ", and told that the witness of `Held` reaches `spin`, "which is kept folded", though `On` unfolds and nothing waits on `run`. Control: with `run(n) => Io/pure(n)` the same mismatch carries no such line. Cause: `kept_folded` (`curios-elab/src/report.rs`) searches the names of a side as it is held, and takes a name that stands as written for one the side stands on.

**One fact is told four ways.** A definition is "not shown to end" (`curios-pipeline/src/compile.rs`), "not known to terminate" or "not known to descend", or its recursion "does not descend" (`KeptFolded`), these three in `curios-elab/src/error/display.rs`, and whoever meets two of them may take them for two faults.

## How peers answer it

- **Idris** names the path, in the words of what its check knows: `` mult is not total, possibly not terminating due to recursive path Main.mult -> Main.mult -> Main.mult `` ([Idris 2's source](https://github.com/idris-lang/Idris2/blob/7727b3047a6fdb14df02b8076e0f264301204afd/src/Core/TT.idr#L295)).
- **Agda** names every function its check failed for and lists the calls it could not show to decrease, each at its place ([a thread quoting it](https://lists.chalmers.se/pipermail/agda/2020/012092.html)).
- **Lean** states what it tried and could not show, a reason for each parameter structural recursion was tried on, and the way out, `termination_by` ([its reference](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/#structural-recursion)).
- **To adopt:** one account whoever asks, as each of the three has one message for a failed check; Agda's places, a step a note, which [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states already; and every peer's wording, the check's failure and never the program's.

## The design

- **One account, built in one place.** It is the circuit of the recursion that does not descend, recorded beside its verdict and stated by one function (`Classified::undescended_stated`, with `undescended_notes` for its calls, `curios-elab/src/error/display.rs`), and every refusal that rests on a definition not known to terminate states it: a recursion with no value, a comparison stuck on a member, a type that stands on a definition kept folded, and a bound whose term stands for nothing.
- **A term that stands for nothing is said to.** A member kept folded is looked for through a stuck operation's operands as at its head, `blocker` left as it is, since a type's being stuck is what the checkers ask of it; a bound or a comparison stuck on one names the member and its account in the place of a value it fails at or of two types.

## Stage 2: every refusal that rests on one states it

The bound's refusal and the comparison's ask the one question, through a stuck operation's operands; the same look finds a definition whose goal stands, told in the line a mismatch at its head has today; the line on a definition kept folded is the account's, and is told only of a definition that still stands in what the side reduces to.

**Check.** Both programs over `g` and `h`, each with `h` written first and with `g` written first, name `g` and its circuit, and a bound over a parameter still names the value it fails at. The mismatch at `Held/On(@Nat, Nat)` carries no line of `spin`, and `a_monadic_type_computation_that_does_not_descend_stays_folded` keeps its own. The bound `held(a) < 3` and the mismatch over `held(a) + 1` name `held` and its goal, and with `held`'s body written neither carries the line.

## Retirement

[A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the one account; [A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md) is held to what its refusals now print, and `documentation/usage.md` where it shows one. Once stage 2 lands, the specification is deleted.
