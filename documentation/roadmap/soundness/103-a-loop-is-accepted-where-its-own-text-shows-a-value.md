# A loop is accepted where its own text shows a value

A function not shown to end is accepted only where the certifier finds a value of the type it answers, since a loop at an empty type would prove anything ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). The certifier looks for that value in the type and in the function's parameters (`witness`, `curios-cert/src/certifier/witness.rs`). Two ordinary loops are refused for want of one, though each states in its own text that there is one: a search handed a proof that what it looks for exists, and a loop that writes its answer in one of its arms.

**Not refined yet.** Its next step is a decision, put to the user: the designs below, each with its argument that it lets no loop at an empty type through.

## What is refused today

Each program was run with its control at the compiler built from `COMMIT`.

**A search handed a proof that it will succeed.**

```text
induct Somewhere(p: (Nat) -> Bool): Prop
| somewhere(at: Nat, @ok: Holds(p(at)))
end
struct Found(p: (Nat) -> Bool): Type { at: Nat, @ok: Holds(p(at)) }
let search(p: (Nat) -> Bool, @h: Somewhere(p), n: Nat) -> Found(p) =>
    match p(n)
    | true => Found { at = n }
    | false => search(p, @h, n + 1)
    end;
```

"No value of what it answers, `Found(p)`, was found." With `otherwise: Found(p)` as a parameter in the proof's place it is accepted. Without either it is refused, as it must be: `p` may hold of nothing. No term takes data out of a proposition, so the certifier opens no given proof while it builds a value.

**A loop that writes its answer.**

```text
let settle(n: Nat) -> Vec(Nat, 2) =>
    match n == 7
    | true => Vec/cons(1, Vec/cons(2, Vec/nil()))
    | false => settle(n + 1)
    end;
```

It is refused the same way. Carrying a `v: Vec(Nat, 2)` as a parameter, it is accepted, and so is a loop at `Vec(Nat, 0)`. The search never reads the body, and it cannot build the value from the type: `/std`'s `Vec` is a list beside a proof of its length, and the search takes the first list there is, `[]`, whose length is not 2.

**What an author does instead** is take a value the caller has to make up, or answer an `Option` whose `none` every caller has to handle though it never comes.

## Designs

- **For the proof: the certifier shows that the type has a value, where today it builds one.** It builds a proof of a proposition that holds a value of the type, and there it may open a given proof by a match. This takes one family in `/sys`, a slot of the registry for it and one more case of the search.
- **For the written answer: an arm's answer is a candidate.** An answer that calls no member of the group, and that types under the function's parameters alone, is a value of the type under them. It is typed by the certifier's own check, as every candidate is. An answer that needs what its arm learned does not type there and is passed over.
- **For the written answer, instead: a constructor's index is solved** against the one asked, as a match solves an arm's. It reaches a family indexed by its length, which is refused at 2 too, and not `/std`'s `Vec`, whose proof constrains a list already chosen.

Recommended: the first two. Neither has been tried.

## Open

- Whether a proof that the type has a value is enough. The rule needs no more than that, by reading, and the argument is to be written into the decision before the rule moves.
- Whether an arm's answer may name what the arm binds, where the arm is taken for some values and not for others. As stated above it may not.
- Both designs grow the trusted base, in the code [a charter](000-charters.md) names as a way to a false proof, so [a hunt](../../../.claude/commands/hunt-false.md) of that charter follows what lands.

## Verification and retirement

`search` and `settle` are accepted. These stay refused: `search` without its proof, `let spin(k: Nat, n: Nat) -> Vec(Nat, n) => spin(k, n);`, and a loop at an empty type under every given the charter names. The decision states what the search opens and what it reads of the body, and this file is deleted.
