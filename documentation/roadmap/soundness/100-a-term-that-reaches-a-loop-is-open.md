# A term that reaches a loop is open

**An incompleteness.** A `match` on a value that names no parameter tells its arms nothing, and where the value comes from a recursion not shown to end, nothing else tells them either. So a correct program is refused at the top of a file and accepted once the same lines stand in a function handed the value.

**Its next step is a delivery**, stage 1.

## What is wrong today

Seen on 2026-12-28 by `check`, with the compiler built from `59c6a313d4`, over `let found: Nat = steps(6, 0);`, `steps` counting the steps of 6 down to 1 and not shown to end:

| Program | At the top | In a function of `found` |
| --- | --- | --- |
| `match found < List/length(names) \| true => List/get(names, found) \| …` | undischarged bound | accepted |
| `match found \| 0 => 0 \| k + 1 => need2(found) end` | undischarged bound | accepted |
| `match (found < 9, found < 9) \| (true, true) => 1 \| (false, false) => 0 end` | missing arm | accepted |

So is a proof by `Eq/refl()` of what an arm says: that `found < 9` is `true` in its `true` arm, that `found` is `k + 1`, that `steps(6, 0) < 9` is `true` under a match on `found < 9`. Controls: the same over a definition that ends is accepted, since it computes; and each is refused in the other arm, after the match, and of `steps(7, 0)`.

An arm knows its case by an equation both checkers record of the scrutinee, and none is recorded of a term that names no local (`records_case_equation`, `curios-analysis/src/case_equation.rs`). The reason given is that such a term computes to its case ([Case equations and their key](../../design/soundness/case-equations-and-their-key.md)). One that reaches a recursion not shown to end does not: neither checker unfolds the recursion, so it stands for an unknown value, as a local does. Inside the recursion's own group the same match is accepted, since a member under way is a local there: over `let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end;`, `match g(0) < 3 | true => need(g(0)) | false => 0 end` stands in the body of `h`, and is refused in any declaration after the two.

**A definition a goal is written in stands so too**, until the goal is filled: over `let hole: Nat = ?;`, `match hole < 9 | true => need(hole) | false => 0 end` is refused beside the goal, a fault that is none.

## How peers answer it

- **Lean** compiles a `partial def` to an opaque constant, and hands an arm its equation as a hypothesis whatever the scrutinee names ([Definitions](https://lean-lang.org/doc/reference/latest/Definitions/Definitions/), [Pattern Matching](https://lean-lang.org/doc/reference/latest/Terms/Pattern-Matching/)).
- **Agda** unfolds no definition marked `NON_TERMINATING` while it checks ([Termination Checking](https://agda.readthedocs.io/en/latest/language/termination-checking.html)), and abstracts the scrutinee of a `with` out of the goal and the context, whatever it names ([With-Abstraction](https://agda.readthedocs.io/en/latest/language/with-abstraction.html)).
- **GHC** remembers what a type family's application reduces to, and has had to drop from that cache what rested on a given equation once the given was gone ([the commit](https://mail.haskell.org/pipermail/ghc-commits/2020-November/047151.html)): the hazard below.
- **To adopt:** what an arm knows does not depend on whether its scrutinee names a parameter. **To avoid:** a remembered answer that outlives the equation it was read under.

## The design

- **One question, of a term's names.** A term names a loop where it names a definition whose verdict is not `Total`: a recursion not shown to end, what is closed over one, or one with no verdict yet, as a member of a group under check has none, nor a definition that waits on a goal. Each checker answers from its own verdicts.
- **What an arm may speak of.** An equation is recorded of a scrutinee that names a local or a loop, and that is no value former, as today.
- **An equation about a loop is marked as it is recorded**: where its key, its second spelling or its value names one. A value counts, since under `g(n)` held `found` a guard on `f(g(n))` is spelled `f(found)`. A restatement records again, and is marked at the solution.
- **While a marked equation is in view, a term that names a loop is the scope's**, as one that names a local is: it is put to the equations, looked up and filed with the scope's answers alone, and not taken by the closed machine. In a view that shows none, a settlement's among them, it is the declaration's, as today.
- **So a program with no arm about a loop pays nothing.** The names of a scrutinee are asked about where its equation is recorded, and no other term's are but under a marked equation.
- **A term that names no loop is never the scope's for this.** Reducing it meets none: a `Total` definition's type and body name none, a proof unfolds to nothing, and a family's own cases are read by typing and by no reduction.
- **An equation whose key names no local may be met inside any guard.** The filter in front of the equations carries what an arm binds to a guard by a local two keys share (`reaches`, `curios-analysis/src/case_equation.rs`), and a loop's key shares none: with that left as it is, under `match found < 9 | true` and `match found | k + 1`, the bound `k < 9` is refused, where it is accepted of a stuck call that names a parameter. No name of a guard tells that it does not hold the loop, since a definition's name hides what it is closed over, so such an equation is followed for every guard.
- **The question is no read of the scope; its answer is one, where it is yes.** The elaborator keeps an answer for as long as the deepest frame it read stands. To ask reads no frame, and a term that names a loop reads the frame of the marked equation.
- **A closed proof is still its one constructor**, a loop named in it or not: the step rests on the loop's type having a value.

**Why it is sound.** A loop is an unknown constant of its type, and what is proved of it holds of any value there ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). Put such a value in its place, and the scrutinee computes: in the arm it computes to, the equation holds by reduction, and every other arm is one no reduction takes. That is the case of a local handed a value. What must hold beside it is that no answer read under the equation outlives its arm. Such an answer is of a term that names a loop, read while a marked equation is in view, so it is filed with the scope's, which go wherever an equation is recorded or retracted.

**Why a term has one answer where it is asked.** Which table answers and whether the machine runs follow from the term and from the equations in view, never from what was asked before. So clearing every table at every boundary changes no module, which is the rule of [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md).

**What it costs**, by a prototype in instructions, on one processor: making `/std` from nothing 0.3 % more. A proof computed over a table of 6400 entries that hold a loop costs what it did outside such an arm, and 3.7 times as much inside one, where the machine stands aside.

## Rejected

- **Such a term the scope's everywhere**, in an arm or out of one, asked at every lookup: this specification's design until 2026-12-28, which gave such a term one treatment wherever it stands. Every declaration is then asked, 5.8 % more for `/std`, and the proof over the table takes 3.6 times as long though no arm speaks of a loop.
- **The tables emptied, and the machine withheld, while such an equation stands**, with a term looked up as before: an answer filed for good ahead of the arm is served inside it. Here such a term is looked up with the scope's answers alone.
- **A bit on the term**, beside the one that says it names a local: a term is made before the definitions it names are judged.
- **An arm's case handed over as a proof**, in the elaborator alone: written and working for a `Bool`, in some 550 lines, and of no use to a match on a number or a family.
- **The call made a parameter of the match**, as an author does by hand: it reads spellings, and an arm may name the call by another.
- **Every scrutinee recorded**: one that computes would have its reduct remembered beside an equation that denies it. The certifier's README rejects this, and its reasons hold there; of a term that names a loop they are met by the rule above.

## What stays out

- A check that ends and takes long, `match slow(n) < 9 | true => need(slow(n))` at a written `n`: it computes, so it is no unknown, and only the budget stops it.
- A computation over closed data that holds a loop, inside an arm about a loop, is taken by the recursive strategy, as the same computation over a parameter is.
- A call no checker unfolds, spelled two ways under two facts that hold one another: under `match steps(n, 0) | 0` and `match h(steps(n, 0), n) | false`, the elaborator accepts the claim on `h(steps(n + 0, 0), n)` and the certifier refuses it. It is so today over a parameter, and this work lets a closed call reach it, `steps(2 * 3, 0)` beside `steps(6, 0)`, which both refuse today. It is `main`'s to mend; the program is held as a test where both checkers judge it alike by then, and otherwise the landing says that they differ.
- What else the filter admits. A term that names no local passes it whole, so under a marked equation it is put to every guard around it. How a guard is found is [An arm's fact is spelled once and found by its form](205-an-arms-fact-is-spelled-once-and-found-by-its-form.md)'s.

## Stages

1. **The certifier records.** The verdicts a walk settles move from the walk's `Totals` to the certifier's environment, beside the applications it files, so that a reduction reads them. The shared rule asks its host whether a term names a loop, where it asked whether it names a local, and the certifier marks what it records. Check, in Curios/Core: a match on a `Bool`, on a number and on a family's value that names a loop, and one through a definition, each accepted with a proof resting on its equation, and refused with it in the other arm, after the match and before it; the same under an arm's restatement, and of an answer remembered before the arm; two guards on one loop, the second a number's; two facts that cannot hold together, refused past their arm; the memos' audit of `/std`. No program changes, the elaborator refusing first. Its charter is filed with it.
2. **The elaborator records, and the documents say so.** Check: the three programs above and the goal's, each beside its function; `k < 9` under `match found < 9 | true` and `match found | k + 1`; a table of programs each judged as its twin over a stuck call is; a check at a wrong bound, still refused; a loop of another unit; a recompile in which the recursion comes to end, and one in which it ceases to; the library's module unmoved, and its audit with no answer kept. The advice to hand a value to a function that guards it holds of nothing any more and goes, with its test. The decisions named here, the certifier's README and the closed machine's own text each give the old reason, and are restated.

## Verification and retirement

The suites under `rules/`, `matching/`, `bounds.rs`, `stopped.rs` and `recursion/`, the memos' audit of `/std` both ways, the records' suites of `curios-pipeline`, and `/std` made from nothing for at most a hundredth more than before. The rule goes to the two soundness decisions named above and to what [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) says of a remembered answer, and this file is deleted.
