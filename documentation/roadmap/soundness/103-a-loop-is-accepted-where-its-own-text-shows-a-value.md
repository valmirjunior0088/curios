# A loop is accepted where its own text shows a value

A function not shown to end is accepted only where the certifier finds a value of the type it answers, since a loop at an empty type would prove anything ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). The certifier looks for that value in the type and in the function's parameters (`witness`, `curios-cert/src/certifier/witness.rs`). It takes the first value it meets at each step and goes back on none, so ordinary loops are refused though their own text shows a value: one that answers a number under a bound its default does not meet, one that writes its answer in an arm, and a search handed the place where what it looks for is. **The search moves to the elaborator, which writes the value it finds beside the loop, and the certifier types what is written** (decided by the user on 2026-12-22).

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

**What an author does instead** is take a value the caller has to make up, or answer an `Option` whose `none` every caller has to handle though it never comes.

**A loop whose answer holds a proposition it is given.** Seen with the compiler built from `653a994e5`.

```text
pub struct Held: Type { carrier: Prop, size: Nat }
let d(@P: Prop, n: Nat) -> Held => d(@P, n);
```

"No value of what it answers, `Held`, was found", though `Held { carrier = P, size = 0 }` is one; and `let d(otherwise: Held, n: Nat) -> Held => d(otherwise, n);`, which is handed one, is refused the same way. With `carrier: Type` each is accepted, and so is each with one arm that answers the value. The certifier meets `P` at one level and the `Held` answered at another, with nothing to say that the first is no higher, and what it would need is a constraint of a declaration already closed. An arm that answers the value states it.

## The design

- **The elaborator writes the evidence.** For each member of a group that does not descend it finds a value of `T`, `T` being what the member answers, under the member's parameters. It tries what the certifier builds today, an answer that an arm of the member writes and that calls no member of the group, and a parameter for each part of a value it builds, with its own prover for each bound, and it may go back on a choice. A given proof is opened only for a proof the value holds, since no term takes data out of a proposition.
- **It is written before the declaration's levels close**, so a value that fits only where one level is no higher than another states that of the declaration, as an arm answering it does. What the type's formers build is tried before what the parameters give, so a level is tied only where nothing else is a value.
- **The group keeps it**, a term beside each such member, which Curios/Core's text spells.
- **The certifier types it**, under the member's parameters and at every assignment of the sorts its declaration leaves open. Beside them stands a local for each carrier of an effect the evidence states, at a type the certifier forces itself: `Io`, `Box`, a latch or a handle, or a function that ends in one, which is the fact it takes today. A group with none is refused in the words of today, which the elaborator says first.
- **The evidence names no member of its recursion, in a proof no more than in what runs.** What is asked is whether the recursion returns, and its own member would answer by itself: over `struct S: Type { n: Nat, @ok: False }`, `S { n = 0, @ok = f(u).ok }` types at what a loop `f(u: {}) -> S` answers, and accepted, `f(()).ok` would prove `False`. A type it writes, a parameter's, a list's element or what a family or a structure is given, may name a member that stands before its own, as the type asked may. It may name a definition that stands before its recursion, one not shown to end among them, which has a value of its own by then.
- **The search leaves the certifier**, `curios-cert/src/certifier/witness.rs` with it.

**Rejected.** The certifier's search taught more: a given proof opened through a family of `/sys` and a slot of the registry for it, and an arm's answer tried as a candidate. It puts a name of the library and more search into the trusted base, where the certifier "invents nothing" ([An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md)); it refuses `search` handed the two parts of its proof still, unless it also goes back on a field it built; and the next loop refused would ask for the next rule. **Rejected.** A proof that the type has a value, `(P: Prop, k: (T) -> P) -> P` in Core's own types, which would accept `search`. With `Some(T)` for that type, the loop `let pick(@T: Type, h: Some(T)) -> T => pick(@T, h);` would have `h` as its evidence, and `pick` turns "there is a value" into one at every type. So it gives each type a function to itself that is constant, by irrelevance, which decides equality at every type, between types too, and by a function a program can hold, where strict positivity rests on no closed function telling two types apart ([Strict positivity, modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md)). With `pick` for a parameter `main` accepts a proof that `(T: Type) -> Some(Dec(T))` is false, which classical logic holds, and one that function extensionality is false, from which the laws of [Sequencing and embedding state their laws](../prelude/300-sequencing-and-embedding-state-their-laws.md) are proved; it refuses the second with the identity for the constant function. No closed `False` was built. **Rejected.** A constructor's index solved against the one asked, as a match solves an arm's: it reaches a family indexed by its length and not `/std`'s `List/Sized`, whose proof constrains a list already chosen.

## How peers answer it

- **Lean 4** asks that the type of a `partial def` be inhabited: its elaborator looks for a value, then for a proof that there is one, from which its axiom of choice takes a value, and hands the kernel a constant whose value is written ([`mkInhabitantFor`](https://raw.githubusercontent.com/leanprover/lean4/master/src/Lean/Elab/PreDefinition/MkInhabitant.lean)). Curios has no such axiom.
- **Rocq** writes `search` as a function that ends, recursing on a proof that a witness lies ahead ([`ConstructiveEpsilon`](https://rocq-prover.org/doc/v8.19/stdlib/Coq.Logic.ConstructiveEpsilon.html)), which takes data out of a proposition where Curios takes none.

## Open

- **What evidence names in a type.** Written as a function of the member's parameters, it writes their types at its binders, and a value writes the types it is built at; either may name a sibling or a loop that has finished. The group may store only what stands beneath the parameters, which the certifier opens at the member's own type, and a type the value writes is still read, for a member it may not name. The prototype settles it over `let spin(n: Nat) -> Nat => spin(n);` and `let held(k: Nat) -> List(List/Sized(Nat, spin(0))) => held(k);`, accepted today, where `held` at `List/Sized(Nat, 2)` is refused.
- **What the stored evidence costs**: how many groups of `/std` do not descend, and what each unit's image gains by a term beside each of their members.
- **Whether a proof may stand as evidence where each value could be tried in turn**, every part of the answer that runs being a scalar and every proof in it one that is decided. It would accept `search`, with nothing chosen that a program could not find, and it is a new rule of the certifier about the shape of a type. It is no part of this specification; added later, it refuses no program accepted before it.
- **Whether an arm's answer may name what the arm binds**, where the arm is taken for some values and not for others. As stated it may not, since it is typed under the member's parameters alone.
- **An author's own evidence**, written where the elaborator finds none, is not part of this and becomes possible with it.
- **What the search reads of its scope.** The search in the certifier (`witness`, `curios-cert/src/certifier/witness.rs`) takes each local in scope but the members being checked for a value it is given. By reading, its one caller is entered from a declaration, where the scope holds those members and nothing else, so only a function type's own parameters are ever given. What would settle it: an assertion there that every local in scope is a member being checked, under `curios-cert`'s tests and a certification of `/std`; `a_value_nested_twice_as_deep_costs_the_search_about_twice`, which hands the search a scope by hand, is the control.

## Stages

1. **The certifier reads evidence.** A prototype first, then the delivery: the elaborator writes what the certifier's search finds today, the group keeps it, and the certifier types it. **Check.** Every group of `/std` that does not descend is accepted, and what each unit's stored size gains is read; a loop at an empty type is refused with evidence forged for it in Curios/Core, a loop that answers `Prop`, `let P(n: Nat) -> Prop => P(n + 1);`, is accepted where the program writes `True`, the search building no proposition, as the decision says; among the forgeries one that names the member itself in what runs, by its binder and by its declared name, one that names it in a proof alone, one that names it in a type, one that names a definition standing after its recursion, one that names a definition an edit then removes, over a baseline, `f` of `a_loop_takes_no_value_from_a_recursion_that_hands_itself_on`, one that states a carrier's local at a type that ends in no carrier, and one that is a value at one sort its declaration leaves open and not at the other; no verdict of the board moves. It makes stale the sentence of the totality decision that no value is written beside a group, with the rejection of one, `curios-cert/README.md`'s account of the search, and the tests by which a loop with no value is refused by the certifier alone (`for_no_value_alone`, `curios/src/tests/rules/test_support.rs`). In the decision it also makes stale that the certifier builds the value, and that the search is the only guard of what a loop answers: the typing of the evidence is, with the conditions on what it names and states. It guards nothing else: that no checker opens a loop, that a member's type names the members before it alone, and that no other descent rests on the loop being folded are held as they were. **Nothing else reads it.** It is a term of its item, so what is asked of every term of one, its levels, its sorts, what it mentions, the order it puts declarations in, what its typing read and its digest, is asked of it. No reduction takes it, no summary is filed of it and no size is read off it: a loop stands for nothing, and so its value may be any term. Both `d`s are accepted, and each states the constraint its accepted control states today. The refusal writes what the member answers as a program writes it, where the type runs over several lines and where it is a witness's method, whose concept wrote it: over `struct Never(n: Nat): Type { ok: Holds(n < 0) }`, `Never(m + 1)` in both. `Declared::quoted` (`curios-pipeline/src/compile.rs`), which quotes the source for want of that, goes.
2. **The elaborator finds more**: `up`, `settle`, and `search` handed the two parts of its proof. **Check.** Each accepted, and refused without what shows its value.

[A charter](000-charters.md) names the search as a way to a false proof. Stage 1 restates it over a rule that is then the typing of a term, with what that term may name and state, and neither stage waits for [its hunt](../../../.claude/commands/hunt-false.md), as the user decided on 2026-12-27.

## Verification and retirement

`up`, `settle`, and `search` handed the two parts of its proof are accepted. These stay refused: `search` handed the proof itself, and handed neither, `pick`, `let spin(k: Nat, n: Nat) -> List/Sized(Nat, n) => spin(k, n);`, the same at `List/Sized(Nat, 2)`, whose text shows no value though the type has one, and a loop at an empty type under every given the charter names. The decision states what evidence is and what the certifier holds it to, in place of its rejection of a value written beside the group, and this file is deleted.
