# Only a declaration recurses, and the compiler finds which

**Adopted.** Declarations that need one another are one recursion, which the compiler finds. `and`, which joined them by hand, goes, and so does recursion inside a block (decided by the user on 2026-12-24). What it buys: a function, a type or a witness is written where it reads best and names whatever it needs; a definition and the witness it reads may need each other; a group can be written neither too wide nor too narrow; a keyword with five spellings leaves the language; and every recursion has a name, so nothing has to be written in a term about whether it ends.

It replaces this file's earlier text, which kept `and` and judged a group by its recursions, and `surface/102`, which gave the five spellings one. It reverses what was settled on 2026-12-22, that a group stays written.

**Its next step is a delivery**: stage 2. Stage 1 landed: the compiler finds the recursions among a unit's declarations, as [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) states, and `and` joins nothing it would not find.

## What is wrong today

- **`and` has no job left.** A group written with it means what its members mean written apart.
- **A block holds a member that no other names to a recursion's rules**, and words each refusal as a mention that is not there.
- **A local function that only calls itself raises no lint**, though nothing reads it.
- **A recursion in a term has no name to hold a verdict against.** So each copy carries a mark that says whether it ends, and reports fold the copies back into names.

## The design

6. **Only a declaration recurses.** A `let` in a block does not see itself, so a loop is a declaration, handed as parameters what it read of the block. **A `let` whose value writes the name being bound is refused**, whether or not an outer binding has that name: otherwise a local function meant to call itself would silently call the outer one.
7. **Curios/Core names each recursion by an annotation.** `#{rec = /even}` stands before each member, naming the recursion by its first, and each member is a whole declaration. A recursion of one is written the same way, in place of `#{node = Rec}`. A recursion's members stand together, and its name met again after another declaration is refused.
8. **A recursion calls itself by its name.** Unfolding a member gives a body that calls declarations, not a nameless copy of the recursion. Two recursions are still compared by opening both at one shared unknown ([Conversion recurrence](../../design/soundness/conversion-recurrence.md)), so what is equal stays equal. A recursion not shown to end is equal to itself alone, at the same levels and arguments.
9. **Whether a recursion ends is the certifier's answer and no claim.** `descends` goes from the node and from the text. A recursion shown to end unfolds. One that is not is held under its name with nothing to unfold to, and its answer owes a value, as today. One that the walk shows to end and whose calls, found while typing it, do not descend is refused, as today.

## What it gives up

- **A loop in a block moves to the top level**, and hands on at each call what it read of the block. No program under `programs/` has one; the library and its tests have 31. By hand, `Io/copy` came to 7 lines from 9, `Parse/many0` to 24 from 16 and `List/balanced` to 32 from 15.
- **A local function that is to recurse is refused**, where most languages accept it. Lifting by the compiler could be added later and would break no program.

## Stages

2. **The library, the tests and the documents are respelled**, each member a declaration of its own and each local recursion lifted by hand. *Check:* the library's tests, and a program of `/std/Tui`'s loop run in a terminal.
3. **`and` and local recursion leave the language** (point 6). *Check:* a group, and a local function naming itself, are each refused by a report that says what to write.
4. **A recursion calls itself by its name** (point 8). *Check:* recursions that were equal stay equal, and those that were not stay apart, each kept as a test.
5. **Core holds no recursion inside a term, and no mark that one ends** (points 7 and 9). *Check:* a hand-written recursion that does not end stays folded, and is refused where its answer has no value; one that ends unfolds with nothing written.

## Retirement

The decisions that state what a stage changes are restated as it lands: how witnesses are resolved, how two recursions are compared, a group's levels and its statement that it descends (the READMEs of `curios-core` and `curios-cert`), and the library's rule on steps.
