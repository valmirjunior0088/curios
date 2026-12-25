# Only a declaration recurses, and the compiler finds which

**Adopted.** Declarations that need one another are one recursion, which the compiler finds. `and`, which joined them by hand, goes, and so does recursion inside a block (decided by the user on 2026-12-24). What it buys: a function, a type or a witness is written where it reads best and names whatever it needs; a definition and the witness it reads may need each other; a group can be written neither too wide nor too narrow; a keyword with five spellings leaves the language; and every recursion has a name, so nothing has to be written in a term about whether it ends.

It replaces this file's earlier text, which kept `and` and judged a group by its recursions, and `surface/102`, which gave the five spellings one. It reverses what was settled on 2026-12-22, that a group stays written.

**Its next step is a delivery**: stage 4. Three stages landed: the compiler finds the recursions among a unit's declarations, as [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) states; the library and the test programs are written so; and `and` and recursion in a block have left the language, as [Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md) states. Curios/Core still holds both.

## What is wrong today

- **A recursion in a term has no name to hold a verdict against.** So each copy carries a mark that says whether it ends, and reports fold the copies back into names.

## The design

7. **Curios/Core names each recursion by an annotation.** `#{rec = /even}` stands before each member, naming the recursion by its first, and each member is a whole declaration. A recursion of one is written the same way, in place of `#{node = Rec}`. A recursion's members stand together, and its name met again after another declaration is refused.
8. **A recursion calls itself by its name.** Unfolding a member gives a body that calls declarations, not a nameless copy of the recursion. Two recursions are still compared by opening both at one shared unknown ([Conversion recurrence](../../design/soundness/conversion-recurrence.md)), so what is equal stays equal. A recursion not shown to end is equal to itself alone, at the same levels and arguments.
9. **Whether a recursion ends is the certifier's answer and no claim.** `descends` goes from the node and from the text. A recursion shown to end unfolds. One that is not is held under its name with nothing to unfold to, and its answer owes a value, as today. One that the walk shows to end and whose calls, found while typing it, do not descend is refused, as today.

## Stages

4. **A recursion calls itself by its name** (point 8). *Check:* recursions that were equal stay equal, and those that were not stay apart, each kept as a test.
5. **Core holds no recursion inside a term, and no mark that one ends** (points 7 and 9). *Check:* a hand-written recursion that does not end stays folded, and is refused where its answer has no value; one that ends unfolds with nothing written.

## Retirement

The decisions that state what a stage changes are restated as it lands: how witnesses are resolved, how two recursions are compared, a group's levels and its statement that it descends (the READMEs of `curios-core` and `curios-cert`), and the library's rule on steps.
