# Only a declaration recurses, and the compiler finds which

**Adopted.** Declarations that need one another are one recursion, which the compiler finds. `and`, which joined them by hand, goes, and so does recursion inside a block (decided by the user on 2026-12-24). What it buys: a function, a type or a witness is written where it reads best and names whatever it needs; a definition and the witness it reads may need each other; a group can be written neither too wide nor too narrow; a keyword with five spellings leaves the language; and every recursion has a name, so nothing has to be written in a term about whether it ends.

It replaces this file's earlier text, which kept `and` and judged a group by its recursions, and `surface/102`, which gave the five spellings one. It reverses what was settled on 2026-12-22, that a group stays written.

**Its next step is a delivery**: stage 5. Four stages landed: the compiler finds the recursions among a unit's declarations, as [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) states; the library and the test programs are written so; `and` and recursion in a block have left the language, as [Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md) states; and a recursion calls itself by its name, no term holding one, two of them compared as [Conversion recurrence](../../design/soundness/conversion-recurrence.md) states.

## What is wrong today

- **A recursion of Curios/Core carries a mark that says whether it ends.** It is a claim, which the certifier holds to a recursion that makes it and which costs what a program could have proved where it is left out, of a fact the certifier finds by itself.
- **Curios/Core joins a recursion's members with `and`**, a word no program has, and marks a recursion of one in another way.

## The design

7. **Curios/Core names each recursion by an annotation.** `#{rec = /even}` stands before each member, naming the recursion by its first, and each member is a whole declaration. A recursion of one is written the same way, in place of `#{node = Rec}`. A recursion's members stand together, and its name met again after another declaration is refused.
9. **Whether a recursion ends is the certifier's answer and no claim.** `descends` goes from the node and from the text. A recursion shown to end unfolds. One that is not is held under its name with nothing to unfold to, and its answer owes a value, as today. One that the walk shows to end and whose calls, found while typing it, do not descend is refused, as today.

## Stages

5. **Curios/Core names each recursion, and no mark says that one ends** (points 7 and 9). *Check:* a hand-written recursion that does not end stays folded, and is refused where its answer has no value; one that ends unfolds with nothing written.

## Retirement

The decisions that state what a stage changes are restated as it lands: a group's levels and its statement that it descends (the READMEs of `curios-core` and `curios-cert`).
