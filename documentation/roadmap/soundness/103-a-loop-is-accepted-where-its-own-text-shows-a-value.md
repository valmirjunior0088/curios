# A loop is accepted where its own text shows a value

A function not shown to end is accepted only where the certifier finds a value of the type it answers, since a loop at an empty type would prove anything ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). The certifier looks for that value in the type and in the function's parameters (`witness`, `curios-cert/src/certifier/witness.rs`). It takes the first value it meets at each step and goes back on none, so ordinary loops are refused though their own text shows a value: one that answers a number under a bound its default does not meet, one that writes its answer in an arm, and a search handed a proof that what it looks for exists. **The search moves to the elaborator, which writes the value it finds beside the loop, and the certifier types what is written** (decided by the user on 2026-12-22).

**Its next step is stage 1**, a prototype in a scratch tree.

## What is refused today

Each program was run with its control at the compiler built from `bc0241a6e`.

**A loop whose answer is bounded.**

```text
struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
let up(n: Nat) -> Positive =>
    match n == 7
    | true => Positive { n = 7 }
    | false => up(n + 1)
    end;
```

"No value of what it answers, `Positive`, was found." Without the field `@ok` it is accepted. A structure's first field is built alone, `0` for a `Nat`, and the next field's proof is then asked about `0`, so any structure whose default does not meet its own bound is refused.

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

"No value of what it answers, `Found(p)`, was found." With `otherwise: Found(p)` as a parameter in the proof's place it is accepted. Without either it is refused, as it must be: `p` may hold of nothing. No term takes data out of a proposition, so the certifier opens no given proof while it builds a value. Handed the two parts of the proof in its place, `at: Nat` and `@ok: Holds(p(at))`, it is refused as well: the field `at` is built as `0`, and nothing shows `p(0)`.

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

## The design

- **The elaborator writes the evidence.** For each member of a group that does not descend it finds a term of `(P: Prop, k: (T) -> P) -> P`, `T` being what the member answers, under the member's parameters. That type says that `T` has a value in Core's own types, naming nothing of the library, and it is a proposition, so a given proof may be opened to build a term of it. The elaborator tries what the certifier builds today, an answer that an arm of the member writes and that calls no member of the group, and what a given proof holds, with its own prover for each bound, and it may go back on a choice.
- **The group keeps it**, a term beside each such member, which Curios/Core's text spells.
- **The certifier types it**, under the scope the group stands in, the member's parameters, and a local for each carrier of an effect it is told has a value, a function that ends in `Io`, `Box`, a latch or a handle, which is the fact it takes today. The evidence is refused where it names, in a place that runs, a member of its group or of any group being checked around it, whose descent is shown with this one folded; a type it carries may name one. It is a proof, and is held to proof totality as any other: it reaches no definition not known to terminate, and holds no group of its own that does not descend. A group with none is refused in the words of today, which the elaborator says first.
- **The search leaves the certifier**, `curios-cert/src/certifier/witness.rs` with it.

**Rejected.** The certifier's search taught more: a given proof opened through a family of `/sys` and a slot of the registry for it, and an arm's answer tried as a candidate. It puts a name of the library and more search into the trusted base, where the certifier "invents nothing" ([An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md)); it refuses `search` still unless it also goes back on a field it built; and the next loop refused would ask for the next rule. **Rejected.** A constructor's index solved against the one asked, as a match solves an arm's: it reaches a family indexed by its length and not `/std`'s `Vec`, whose proof constrains a list already chosen.

## How peers answer it

- **Lean 4** asks that the type of a `partial def` be inhabited: its elaborator finds the instance and hands the kernel a constant whose value is written.
- **Rocq** writes `search` as a function that ends, recursing on a proof that a witness lies ahead ([`ConstructiveEpsilon`](https://rocq-prover.org/doc/v8.19/stdlib/Coq.Logic.ConstructiveEpsilon.html)), which takes data out of a proposition where Curios takes none.

## Open

- **What evidence names in a type.** Its binder writes the member's own type, which may name a sibling or a loop that has finished. Either the group stores only the term beneath `P` and `k`, both opened by the certifier at its own type, or the condition reads no type. The prototype settles it over `let spin(n: Nat) -> Nat => spin(n);` and `let held(k: Nat) -> List(Vec(Nat, spin(0))) => held(k);`, accepted today, where `held` at `Vec(Nat, 2)` is refused.
- **What the stored evidence costs**: how many groups of `/std` do not descend, and what each unit's image gains by a term beside each of their members.
- **That a proof that the type has a value is enough.** The rule needs no more, by reading, and the argument is written into the decision before the rule moves. Against it, seen on 2026-12-24: with `Some(T)` for `(P: Prop, k: (T) -> P) -> P`, the loop `let pick(@T: Type, h: Some(T)) -> T => pick(@T, h);` has `h` as its evidence, so it would be accepted, where it is refused today, and it turns "there is a value" into one at every type, which no term of Curios does. With a `pick` for a parameter, `main` accepts a proof that `(T: Type) -> Some(Dec(T))` is false, by the family that refutes a function deciding every type ([Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md)), so Curios would refute what classical logic holds. It would refute function extensionality too, which the laws of [Sequencing and embedding state their laws](../prelude/300-sequencing-and-embedding-state-their-laws.md) are proved from: `pick` gives each type a function to itself that is constant, by irrelevance, so equality is decided at every type, and with extensionality that decides which types are empty. `main` accepts that proof with `pick` and extensionality for parameters, and refuses it with the identity for the constant function. No closed `False` was built. But equality decided at every type is decided between types too, and by a closed function, where strict positivity reads a datum as one value at every type because no closed function tells two types apart. So evidence that lets `pick` through waits until that reading is changed. The other form is a value of `T` itself, written under the member's parameters: it keeps `up` and `settle` and gives up `search`, whose value only a proof holds. Between the two, a proof may stand as evidence where each value could be tried in turn, every part of the answer that runs being a scalar and every proof in it one that is decided: it keeps `search`, and is a new rule of the certifier about the shape of a type. It is the user's choice, and it can be loosened later.
- **Whether an arm's answer may name what the arm binds**, where the arm is taken for some values and not for others. As stated it may not, since it is typed under the member's parameters alone.
- **An author's own evidence**, written where the elaborator finds none, is not part of this and becomes possible with it.

## Stages

1. **The certifier reads evidence.** A prototype first, then the delivery: the elaborator writes what the certifier's search finds today, the group keeps it, and the certifier types it. **Check.** Every group of `/std` that does not descend is accepted, and what each unit's stored size gains is read; a loop at an empty type is refused with evidence forged for it in Curios/Core, among the forgeries one that names the member itself, one that names a loop of another group, one that encloses a loop of its own, and one that names a member of a group being checked around it, `down` of `a_recursion_takes_no_value_from_a_group_being_checked_around_it`; no verdict of the board moves. It makes stale the sentence of the totality decision that no value is written beside a group, with the rejection of one, `curios-cert/README.md`'s account of the search, and the tests that say the elaborator refuses nothing for want of a value (`refused_for_no_value_alone`, `curios/src/tests/rules/totality_no_value.rs`).
2. **The elaborator finds more**: `up`, `settle`, `search`, and `search` handed its two parts. **Check.** Each accepted, and refused without what shows its value.

[A charter](000-charters.md) names the search as a way to a false proof, so [a hunt](../../../.claude/commands/hunt-false.md) of that charter follows stage 1, over a rule that is then the typing of a term.

## Verification and retirement

`up`, `settle` and `search` are accepted. These stay refused: `search` without its proof, `let spin(k: Nat, n: Nat) -> Vec(Nat, n) => spin(k, n);`, the same at `Vec(Nat, 2)`, whose text shows no value though the type has one, and a loop at an empty type under every given the charter names. The decision states what evidence is and what the certifier holds it to, in place of its rejection of a value written beside the group, and this file is deleted.
