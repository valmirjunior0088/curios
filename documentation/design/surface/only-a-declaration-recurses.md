# Only a declaration recurses

**Decision.** What calls itself is a declaration, and so is each of several that need one another, which the compiler finds and nothing joins by hand ([A declaration is a function of what it reads](../compilation/a-declaration-is-a-function-of-what-it-reads.md)). It is written [`def`](a-declaration-is-written-def-and-a-let-only-binds.md), and a `let` is named only by what follows it. One whose own type or value writes the name it binds is refused, whether or not something outside the block has that name, and the report says what to write: the function as a declaration beside the one its block stands in, handed as parameters what it read of the block, facts included.

**Rationale.**

- **The top level does the same work.** A declaration names every other wherever each is written, so functions that call one another need nothing said, and a loop beside the function that runs it computes what it computed inside. What it gives up is reading its block's names without being handed them, and a value that holds itself and is made of what a block computes, which as a function is made again at each read.
- **Every recursion has a name.** Whether it ends, what a report calls it and what it is compared by are said of the declaration, once, where a recursion inside a term is met again wherever its block is carried.
- **A fact is a parameter.** A loop that stood under a test knew what the test established by where it stood. Handed the fact, `@h: Holds(left <= List/length(values))`, it says in its own signature what it rests on, and each call shows it.
- **A loop has one value for its whole declaration.** One not shown to end stands for an unknown value of the type it answers, which a term closed over the loop's own parameters shows there is ([A recursion not shown to end answers a type that has a value](../soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). Written in a term, a loop could take that value from a local its text never mentions: in `(_y: A) => (let l(u: {}) -> A => l(u); l(()))` it is `_y`, while two applications of the function are the same `l(())` to a checker, so `Eq/refl()` would prove the function constant at every `A`. If every type had a constant function on it, every type would have a decidable equality ([Kraus, Escardó, Coquand and Altenkirch, Theorem 7.2](https://ar5iv.labs.arxiv.org/html/1610.03346)).
- **A name is never read past the binding that writes it.** Where `let go(…) => … go(…)` read an outer `go`, a function meant to call itself would call another one, and nothing would say so. Refused in both cases, the text means one thing wherever it stands.

**Rejected.**

- **A `let` in scope of its own value**, OCaml's `let rec`: a second form of recursion, with rules of its own in every stage and in both checkers, for what a declaration beside it already does.
- **`and` between the members of a recursion**, at the top level or in a block: it says by hand what the compiler finds, and a group written wider or narrower than its cycle is one more thing to refuse.
- **The outer name read in the binding's place**, as a language that shadows reads `let x = x + 1`: it is the silent call above, and a name of its own says what was meant.
- **A loop lifted out of its block by the compiler**: what the loop takes of the block, its facts most of all, would be the compiler's choice and no part of what the author reads.
