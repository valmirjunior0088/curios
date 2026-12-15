# A refusal that rests on a definition not known to terminate gives one account of it

**A bug.** What a program is told of a definition that is not known to terminate depends on which refusal met it. A proof or a type that reaches one is told of it with a step for each definition on the way (`Error::PartialInErasedPosition`, its `Followed` read off the cause each definition's verdict recorded); a comparison stuck on a member of a group still being elaborated is told of the member and its circuit (`Error::MemberNotKnownToTerminate`); a mismatch of a type that stands on one is told in a line of its own that the definition `is kept folded`; and a bound no proof discharged is told a value it fails at. Each finds the definition, and why it does not descend, by a search of its own (`curios-elab/src/totality.rs`, `report.rs` and `error/display.rs`), and each search starts, stops and words itself apart from the others: the steps start at a name the program did not write, a line blames a function for the recursion of a local in it, a bound names a value where its term stands for nothing, and a search whose budget is spent names another cause or none.

**Its next step is blocked** on [A recursion that does not end answers a type that has a value](../soundness/101-a-recursion-that-does-not-end-answers-a-type-that-has-a-value.md), whose work restates `report.rs` and `error/display.rs` where these refusals are worded. Released, its next step is a delivery, stage 1. [A check that only refuses is the certifier's alone](../soundness/102-a-check-that-only-refuses-is-the-certifiers-alone.md) leaves the elaborator this and nothing else of totality, the words of a refusal the certifier makes, so what is stated here is what stays.

## What is wrong today

**The steps to a loop start at a name the program did not write.** Seen with the compiler built from `47bd0d017`: over `pub let spin(@A: Type) -> Io(A) => spin();`, `pub let leave() -> Io(Nat) => spin();` and `pub let lemma(_x: Io(Nat)) -> True => True/qed();`, `pub let p() -> True => lemma(leave());` is told that a proof in `p` reaches `spin`, with a note at `spin`'s own call and the caret under the whole of `lemma(leave())`, and nothing says that `leave` is the call that reaches it. The library's exit is such a loop: over `pub let leave(code: Byte) -> Io(Nat) => Proc/exit(code);`, `pub let p(code: Byte) -> True => lemma(leave(code));` is told that it reaches `/std/Proc/halted`, a definition private to `/std/Proc`, with the one note `` `halted` calls `halted` here `` at `/std/Proc.crs`, and names neither `leave` nor `Proc/exit`. Control: with `foreign abort(Byte) -> Never;`, a `quit` that calls it and a `leave` that calls `quit`, the same proof is told that it reaches `leave`, under `leave()`, with `` `leave` reaches `quit` here `` and `` `quit` reaches `abort` here ``. A proof's position is read as it reduces (`reached_as_reduced`, in `faults`), and where the reduct still names a definition not known to terminate the refusal is by that name: `followed` lists the steps from the name it is handed, here the loop's own member, and the caret is asked of a name the position does not write (`occurrence`), so it falls on the whole term.

**A refusal that rests on a member not known to terminate does not say so.** With `let h(n: Nat) -> Nat => match n | 0 => 0 | _ + 1 => List/get([1, 2, 3], g(0)) end` and `g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end` after it, `g` and `h` do not descend, so `g(0)` stands for nothing in `h`'s body; the report says the bound `Holds(g(0) < List/length(@Nat, [1, 2, 3]))` was not discharged and that `it fails at g(0) = 3`, where `g(0)` reads as `0` to whoever wrote it. With `need(g(0), True/qed())` in the call's place, `need(n: Nat, p: Holds(n == 0)) -> Nat`, it is a type mismatch between `True` and `match g(0) == 0 | true => True | false => /std/Bool/False end`. The report that names the cause exists, `read through a member not known to terminate`, and reaches neither: `read_through_withheld` (`report.rs`) looks for the member at a side's `blocker` (`curios-analysis/src/totality.rs`), which stops at the comparison `g(0) == 0` as at any operation of Core, and the bound's refusal (`Error::UndischargedBound`) never asks.

**A line blames a function for the recursion of a local in it.** `let f(b: Nat) -> Nat => let d: Nat = d; b;`, then `let p: Eq()(f(3), 3) = Eq/refl();`, is refused with `` `f` is kept folded: its recursion does not descend, so no type unfolds it ``. `f` has no recursion, and `d` has: the verdict is the rule's, and its reader is sent to look for a call that is not there.

**A search whose budget is spent names another cause, or none.** Why a definition is not total is found on a budget restored for the report, and each step of the search reads a failure, the budget's among them, as nothing found: a group that does not descend, looked for through what a position writes (`undescending_group`), answers none where a judgment of a group on the way fails, and `divergence_written` then takes the first call of a host row that does not return for the cause; a circuit is none where its search fails (`circuit_through`, and the causes `classify_totality` files); and `followed` ends with no reason where no cause was filed. Read in the code, with no program shown: a refusal may name a host row's call where a group written before it is why, and one with no reason reads as the rule having none.

## How peers answer it

- **Idris** names the path, in the words of what its check knows: `` mult is not total, possibly not terminating due to recursive path Main.mult -> Main.mult -> Main.mult `` ([a question quoting it](https://kiwix.lema.org/stackoverflow.com_en_all_2023-11/questions/73523536/idris-totality-check)).
- **Agda** names every function its check failed for and lists the calls it could not show to decrease, each at its place ([a thread quoting it](https://lists.chalmers.se/pipermail/agda/2020/012092.html)).
- **Lean** states what it tried and could not show, a reason for each parameter structural recursion was tried on, and the way out, `termination_by` ([its reference](https://lean-lang.org/doc/reference/latest/Recursive-Definitions/Structural-Recursion)).
- **To adopt:** one account whoever asks, as each of the three has one message for a failed check; Idris's path, from the name written to what does not return; Agda's places, a step a note, which [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states already; and every peer's wording, the check's failure and never the program's.

## The design

- **One account, built in one place.** `Followed` is it: the name the program wrote, a step for each definition whose recorded cause reaches the next, and what the last writes that may not return, the circuit of a group that does not descend, named by the binding that holds it, or the call of a host row. One function builds it from a name and a position, and every refusal that rests on a definition not known to terminate states it: a proof's or a type's position, a comparison stuck on a member, a type that stands on a definition kept folded, and a bound whose term stands for nothing.
- **It starts at what is written.** What is reached stays the name the reduct holds. The steps are listed from the name the position writes, where that name's recorded causes lead to the one reached, and the caret stands under it.
- **A term that stands for nothing is said to.** A member kept folded is looked for through a stuck operation's operands as at its head, `blocker` left as it is, since a type's being stuck is what the checkers ask of it; a bound or a comparison stuck on one names the member and its account in the place of a value it fails at or of two types.
- **The binding that does not descend is the one named.** Where a definition is kept folded for a group it encloses, the account names that binding.
- **A search that runs out says so**, as *Decided* states, and names no other cause.

## Decided

- **A report's search that runs out says so** (decided by the user on 2026-12-15). `.claude/rules/rust.md` has a refusal by the budget always propagate, and `Probe` (`curios-core/src/reduce.rs`) states why: a site that absorbed it would answer a question it could not afford. A report's search is on a budget restored for it and words a refusal already made, so propagating would put a spent budget in the place of the verdict it was explaining: the account states that its reason was not found within the budget, in a line of its own, and names no other cause, and the search stops at the first step that ran out, where today it goes on to a host row's call. A verdict's search propagates the budget's refusal. The sites that word a refused bound (`curios-elab/src/entailment.rs`, `entailment/facts.rs` and `entailment/report.rs`) and a dead arm's note (`typing.rs`) follow the same line.

## Stage 1: the account starts at the name written

`faults` hands the report the name its position writes beside the one its reduct reaches, and the steps and the caret follow the first.

**Check.** Tests of the report's text: the loop's program reads `` `leave` reaches `spin` here `` with its caret under `leave()`; the exit's, which `a_proof_that_reaches_an_exit_is_refused_as_one_that_may_not_terminate` (`curios/src/tests/host/proc.rs`) holds as a refusal and no further, reads `` `leave` reaches `Proc/exit` here `` and names no definition private to `/std`; the control's three lines stand.

## Stage 2: every refusal that rests on one states it

The bound's refusal and the comparison's ask the one question, through a stuck operation's operands; the line on a definition kept folded is the account's, naming the binding.

**Check.** Both programs over `g` and `h`, each with `h` written first and with `g` written first, name `g` and its circuit, and a bound over a parameter still names the value it fails at. `f` over its local `d` reads that `d` in it calls itself and does not descend, beside a function whose recursion is its own, told as today.

## Stage 3: a search that runs out says so

The account's search stops at the first step whose budget ran out, and says so in a line of its own.

**Check.** A refusal whose account is searched under a budget too small for it states that, shown by a program under `--budget`, and names no host row; with the default budget each report of stages 1 and 2 reads as it did.

## Retirement

[A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the one account and where it starts; `.claude/rules/rust.md` states that a report's search answers a spent budget by saying so, the one exception to its propagating; [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) is held to what its refusals now print, and `documentation/usage.md` where it shows one. Once stage 3 lands, the specification is deleted.
