# A term that reaches a loop is open

**An incompleteness.** A `match` on a value that names no parameter tells its arms nothing, and where the value comes from a recursion not shown to end, nothing else tells them either. So a correct program is refused at the top of a file and accepted once the same lines stand in a function handed the value.

**Its next step is a bounded investigation**, stage 1: what the question costs where no loop is named.

## What is wrong today

Seen on 2026-12-28 by `check` and `run`, over `let found: Nat = steps(6, 0);`, `steps` counting the steps of 6 down to 1 and not shown to end:

| Program | At the top | In a function of `found` |
| --- | --- | --- |
| `match found < List/length(names) \| true => List/get(names, found) \| …` | undischarged bound | accepted |
| `match found \| 0 => 0 \| k + 1 => need2(found) end` | undischarged bound | accepted |
| `match (found < 9, found < 9) \| (true, true) => 1 \| (false, false) => 0 end` | missing arm | accepted |

An arm knows its case by an equation both checkers record of the scrutinee, and none is recorded of a term that names no local (`records_case_equation`, `curios-analysis/src/case_equation.rs`). The reason given is that such a term computes to its case ([Case equations and their key](../../design/soundness/case-equations-and-their-key.md)). One that reaches a recursion not shown to end does not: neither checker unfolds the recursion, so it stands for an unknown value, as a local does. Inside the recursion's own group the same match is accepted, since a member under way is a local there: over `let g(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => h(k) end;`, `match g(0) < 3 | true => need(g(0)) | false => 0 end` stands in the body of `h`, and is refused in any declaration after the two.

## How peers answer it

- **Lean** compiles a `partial def` to an opaque constant, and hands an arm its equation as a hypothesis whatever the scrutinee names ([Pattern Matching](https://lean-lang.org/doc/reference/latest/Terms/Pattern-Matching/)).
- **Agda** abstracts the scrutinee of a `with` out of the goal and the context, whatever it names ([With-Abstraction](https://agda.readthedocs.io/en/latest/language/with-abstraction.html)).
- **To adopt:** what an arm knows does not depend on whether its scrutinee names a parameter.

## The design

- **One question.** A term is open where it names a local, or a definition whose verdict is not `Total`: a loop, or what is closed over one. A member of a group that ends counts so until the group is classified. Each checker answers from its own verdicts. The question replaces "names no local" in four places: where an equation is recorded, where a stuck form is put to the equations, where a reduct is remembered for the declaration, and at the closed machine's gate.
- **Everywhere, and not in an arm alone.** A term that reaches a loop never enters the closed machine and is never remembered past its scope, in an arm or out of one. So it has one reduct, which [A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md) asks for.
- **What names no loop is as it was**, remembered and computed as today.
- **It is asked of the term, and that is enough.** Reducing a term whose every definition is `Total` meets no loop: such a definition's type and body name none, a proof unfolds to nothing, and a type's own cases are read by typing and by no reduction.
- **A closed proof is still its one constructor**, a loop named in it or not: the step rests on the loop's type having a value.

**Why it is sound.** A loop is an unknown constant of its type, and what is proved of it holds of any value there ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). Put such a value in its place, and the scrutinee computes: in the arm it computes to, the equation holds by reduction, and every other arm is one no reduction takes. That is the case of a local handed a value. What must hold beside it is that no equation outlives its arm, which is what the tables and the machine's gate are changed for.

## Rejected

- **A bit on the term**, beside the one that says it names a local: a term is made before the definitions it names are judged.
- **The tables emptied, and the machine withheld, while such an equation stands**: a closed term then has two reducts, by where it was asked first.
- **An arm's case handed over as a proof**, in the elaborator alone: written and working for a `Bool`, in some 550 lines, and of no use to a match on a number or a family.
- **The call made a parameter of the match**, as an author does by hand: it reads spellings, and an arm may name the call by another.
- **Every scrutinee recorded**: one that computes would have its reduct remembered beside an equation that denies it. The certifier's README rejects this, and its reasons hold there; of a term that reaches a loop they are met by the rule above.

## What stays out

A check that ends and takes long, `match slow(n) < 9 | true => need(slow(n))` at a written `n`: it computes, so it is no unknown, and only the budget stops it.

## Stages

1. **The question, asked and counted.** Both checkers ask it at the tables and at the machine's gate; no equation is recorded that was not. Check: the library's module unmoved, or each difference explained; the suites of the closed machine and of the memos; the cost of `/std` and of a program that names no loop, before and after, by the bench. It ends with a choice: go on, answer the question more cheaply, or stop here where a program that names no loop pays for it.
2. **The certifier records.** Check, in Curios/Core: a match on a `Bool`, on a number and on a family's value that reaches a loop, each accepted with a proof resting on its equation and refused with the same proof outside its arm, or in the other arm; the same through a definition, `found`; an answer remembered before the arm, in it, and after it. Its charter is filed with it. No program changes, the elaborator refusing first.
3. **The elaborator records, and the documents say so.** Check: the three programs above, each beside its function; a check at a wrong bound, still refused; a loop of another unit; a recompile in which the recursion comes to end, and one in which it ceases to; the decisions named here, the certifier's README and the closed machine's own text, each of which gives the old reason.

## Verification and retirement

The suites under `rules/`, `matching/`, `bounds.rs` and `recursion/`, the memos' audit of `/std` both ways, and the records' suites of `curios-pipeline`. The rule goes to the two soundness decisions named above, and this file is deleted.
