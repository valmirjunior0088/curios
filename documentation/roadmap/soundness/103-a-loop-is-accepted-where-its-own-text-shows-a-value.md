# A loop is accepted where its own text shows a value

A function not shown to end is accepted only where a value of the type it answers is found, since a loop at an empty type would prove anything ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). The certifier searches for that value in the type and in the function's parameters (`witness`, `curios-cert/src/certifier/witness.rs`), takes the first it meets at each step and goes back on none, so ordinary loops are refused though their own text shows a value. **The search moves to the elaborator, which writes the value it finds beside the loop, and the certifier types what is written** (decided by the user on 2026-12-22).

**Its next step is stage 1**, a delivery. The design was tried whole in a scratch tree, every stage of it: each of the 79 members of `/std` not shown to end was written a value and the certifier typed every one, its own search unused; the programs below were accepted, and their controls refused; and of values forged by hand in Curios/Core none was accepted that is no value.

## What is refused today

Each program was run with its control at the compiler built from `71841b1c4`.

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

**A search handed a proof that it will succeed**, which stays refused, and handed the two parts of that proof, which does not.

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
let settle(n: Nat) -> List/Sized(Nat, 2) =>
    match n == 7
    | true => List/Sized/cons(1, List/Sized/cons(2, List/Sized/nil()))
    | false => settle(n + 1)
    end;
```

It is refused the same way. Carrying a `v: List/Sized(Nat, 2)` as a parameter, it is accepted, and so is a loop at `List/Sized(Nat, 0)`. The search never reads the body, and it cannot build the value from the type: a `List/Sized` is a list beside a proof of its length, and the search takes the first list there is, `[]`, whose length is not 2.

**A loop that answers with what its arm binds.**

```text
let first(f: (Nat) -> Option(Nat), n: Nat) -> Positive =>
    match f(n)
    | some(v) => Positive { n = v + 1 }
    | none() => first(f, n + 1)
    end;
```

It is refused the same way, though what the arm answers is a value whatever `v` is.

**What an author does instead** is take a value the caller has to make up, or answer an `Option` whose `none` every caller has to handle though it never comes.

**A loop whose answer holds a proposition it is given.**

```text
pub struct Held: Type { carrier: Prop, size: Nat }
let d(@P: Prop, n: Nat) -> Held => d(@P, n);
```

"No value of what it answers, `Held`, was found", though `Held { carrier = P, size = 0 }` is one; and `let d(otherwise: Held, n: Nat) -> Held => d(otherwise, n);`, which is handed one, is refused the same way. With `carrier: Type` each is accepted, and so is each with one arm that answers the value. The certifier meets `P` at one level and the `Held` answered at another, with nothing to say that the first is no higher, and what it would need is a constraint of a declaration already closed. An arm that answers the value states it.

## The design

- **What is stored.** The group keeps one term beside each member of a recursion not shown to end, the member's **inhabitant**: a function literal `(c: C, …) => v`, often of no parameter. Its body is a value at the member's type, and its parameters are the carriers of effects the value rests on. A recursion shown to end keeps none.
- **What the certifier asks.** It types the literal where it types the member's signature, before the member is assumed: each parameter's type is a type that, forced, ends in `Io`, a box, a latch or a handle, or in a function that ends in one, and the body is checked at the member's type, at each assignment of the sorts the declaration leaves open. A recursion not shown to end with a member that states none is refused (`Error::NoValue`). It builds nothing.
- **What an inhabitant names is what is in scope there**, as for the member's type: a definition before the recursion, and a member before its own, in a type and in what runs alike, each having a value by then. Its own member, one after it and a definition after the recursion are named by nothing in it, an arm no rule types included, by the scan the member's type is held to (decided by the user on 2026-12-27). The typing guards nothing else: that no checker opens a loop, that a member's type names the members before it alone, and that no other descent rests on the loop being folded are held as they are.
- **What the elaborator tries, in this order.** For a proposition, the prover that fills an omitted proof. What the type's formers build, an argument and an index found by unification. What the parameters give, innermost first: itself, a field or a component, or one applied. For the member's own answer, what an arm writes that names no member the inhabitant may not, a value of its type put first for each thing the arm binds; where one has none, an answer that names it is no value. Where a later entry finds nothing and its type names an earlier one, the earlier is chosen again from what the parameters give.
- **It is found before the declaration's levels close**, so a value that fits only where one level is no higher than another states that of the declaration, as an arm answering it does. Formers are tried before parameters, so a level is tied only where nothing else is a value.
- **The elaborator refuses first**, at the declaration and in today's words, the type written back as a program writes it, with a note at each call that goes round. It judges a declaration once, its sorts left open, so the refusal no longer names the sort at which there is no value. The certifier's `NoValue` is met by Curios/Core alone.
- **A loop at a proposition the prover proves is accepted**, the proof being its inhabitant. **An answer good only under its arm's guard stays refused**: `n` answered as a `Positive` in the true arm of `0 < n` is no value for every `n`.

**Rejected.** The certifier's search taught more: a given proof opened through a family of `/sys` and a slot of the registry for it, and an arm's answer tried as a candidate. It puts a name of the library and more search into the trusted base, where the certifier "invents nothing" ([An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md)); it refuses `search` handed the two parts of its proof still, unless it also goes back on a field it built; and the next loop refused would ask for the next rule. **Rejected.** A proof that the type has a value, `(P: Prop, k: (T) -> P) -> P` in Core's own types, which would accept `search`. With `Some(T)` for that type, the loop `let pick(@T: Type, h: Some(T)) -> T => pick(@T, h);` would have `h` as its evidence, and `pick` turns "there is a value" into one at every type. So it gives each type a function to itself that is constant, by irrelevance, which decides equality at every type, between types too, and by a function a program can hold, where strict positivity rests on no closed function telling two types apart ([Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md)). With `pick` for a parameter `main` accepts a proof that `(T: Type) -> Some(Dec(T))` is false, which classical logic holds, and one that function extensionality is false, from which the laws of [Sequencing and embedding state their laws](../prelude/300-sequencing-and-embedding-state-their-laws.md) are proved; it refuses the second with the identity for the constant function. No closed `False` was built. **Rejected.** A constructor's index solved against the one asked, as a match solves an arm's: it reaches a family indexed by its length and not `/std`'s `List/Sized`, whose proof constrains a list already chosen. **Rejected.** An inhabitant that names a member of its recursion in a type alone: the certifier would have to tell a type from what runs, where its scope answers with nothing to get wrong. **Rejected.** An inhabitant typed once the recursion is found not to end, its members in scope: its own member would then answer by itself.

## How peers answer it

- **Lean 4** asks that the type of a `partial def` be inhabited: its elaborator looks for a value, then for a proof that there is one, from which its axiom of choice takes a value, and hands the kernel a constant whose value is written ([`mkInhabitantFor`](https://raw.githubusercontent.com/leanprover/lean4/master/src/Lean/Elab/PreDefinition/MkInhabitant.lean)). Curios has no such axiom.
- **Rocq** writes `search` as a function that ends, recursing on a proof that a witness lies ahead ([`ConstructiveEpsilon`](https://rocq-prover.org/doc/v8.19/stdlib/Coq.Logic.ConstructiveEpsilon.html)), which takes data out of a proposition where Curios takes none.

## Open

- **Whether a proof may stand as an inhabitant where each value could be tried in turn**, every part of the answer that runs being a scalar and every proof in it one that is decided. It would accept `search` handed the proof itself, and it is a new rule of the certifier about the shape of a type. It is no part of this; added later, it refuses no program accepted before it.
- **An author's own inhabitant**, written where the elaborator finds none, is not part of this and becomes possible with it.

## Stages

1. **The group keeps an inhabitant, and Curios/Core spells it.** `RecMemberScopes` holds it, every pass over a group carries it, what an item names and whether two items are the same read it, and a member's decorator states it, `#{rec = /f, inhabitant = () => …}`. Nothing writes one yet. **Check.** A text that states one reads back as it was written, and two items apart in it alone are two over a baseline.
2. **The certifier types it, the elaborator writes it, and the certifier's search leaves.** With `curios-cert/src/certifier/witness.rs` go `Certifier::aside` and `members_being_checked`, and with the elaborator's refusal `Declared::quoted`. The search written is the whole of the above but for the last two things it tries: going back on an entry, and an arm's answer. **Check.** Every recursion of `/std` not shown to end is accepted, and what each unit's stored size and the library's own cost gain is read. A loop at an empty type is refused with each inhabitant forged for it in Curios/Core: none, no literal, a carrier at a type that ends in none, one that names its own member in what runs, in a proof, in a type, in an arm nothing takes and by its declared name, one that names a member or a definition after it, one that is a value at one sort left open and not at the other, and one that names a definition an edit takes away or puts at another type, over a baseline; and `f` of `a_loop_takes_no_value_from_a_recursion_that_hands_itself_on`. Each has a control that is accepted. No ticket of the board is admitted: four record that the elaborator refuses their programs first, and the loops of the three modules of 2026-12-01 are written an inhabitant, so that nothing but their flaw refuses them. Both `d`s are accepted and state the constraint their control states. The refusal writes `Never(m + 1)` where the type runs over several lines, over `struct Never(n: Nat): Type { ok: Holds(n < 0) }`.
3. **The elaborator goes back on an entry.** **Check.** `up`, and `search` handed the two parts of its proof, are accepted; `search` handed neither is refused, and so is a structure of two bounds with nothing given between them.
4. **An arm's answer is a value.** **Check.** `settle` is accepted, and refused with its answer taken out.
5. **What an arm binds is given a value.** **Check.** `first` is accepted, and refused where its arm answers `Positive { n = v }` under `0 < v`, which `0` in the place of `v` does not meet.

Stage 2 restates the decision, whose rejection of a value written beside the group goes, `curios-cert/README.md` and `curios-elab/README.md` on who finds the value, and the two [charters](000-charters.md) that name the search, over a rule that is then the typing of a term; neither charter is dropped, and no stage waits for [its hunt](../../../.claude/commands/hunt-false.md), as the user decided on 2026-12-27.

## Verification and retirement

`up`, `settle`, `first`, both `d`s, and `search` handed the two parts of its proof are accepted. These stay refused: `search` handed the proof itself, and handed neither, `pick`, `let spin(k: Nat, n: Nat) -> List/Sized(Nat, n) => spin(k, n);`, the same at `List/Sized(Nat, 2)`, whose text shows no value though the type has one, and a loop at an empty type under every given the charter names. The decision states what an inhabitant is and what the certifier holds it to, and this file is deleted.
