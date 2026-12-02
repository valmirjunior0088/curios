# A concept holds its operations, and its laws are a concept over it

`==` and `<` answer wherever a type states its comparison, IEEE's at `Flt` among them, and what a proof, a sort or a map rests on is asked of the types that proved it. A type takes an operator by writing the operation alone, where Rust's `PartialEq` and `PartialOrd` put it, and the laws are a proposition about that dictionary, proved where its witness is declared, so what Rust's `Eq` and `Ord` promise is checked. The laws are stated over the dictionary they are about, which [a concept may take as a parameter](../../design/surface/concepts-resolve-with-global-coherence.md), and hold no copy of it. Its last stage is ready.

## What is missing today

- `Flt` has no witness of `Eql` or `Cmp`, so `==` and `<` refuse a float, and it names IEEE's comparisons instead: `Flt/eql`, `Flt/neq`, `Flt/lt`, `Flt/le`, `Flt/gt` and `Flt/ge`.
- `/std/Flt/internal/Dyadic`, whose `eql` holds two representations of one number equal, has no witness of `Eql`, which asks for no law, and names its `eql`.

## Known

- `Flt`'s six comparisons are `/sys`'s, re-exported by `curios-prelude-build/std/Flt.crs`, beside `Flt/ord`, a total order, and `Flt/identical`, which compares bit patterns. `Flt/neq` is called four times, in `Flt/rounded.crs`, `Flt/signals.crs` and `Flt/Env.crs`.
- `Dyadic`'s `eql` is `curios-prelude-build/std/Flt/internal/Dyadic.crs`'s.
- `Eql` asks for `eql` alone and `Cmp` for `lt` and `le` alone, each proving nothing; `Ord` stands above both, and its laws and `Eql`'s are concepts of their own, `Ord/Lawful` and `Eql/Lawful`.

## Decided

```text
concept Eql(A): Type                     { eql }
concept Cmp(A): Type                     { lt, le }
concept Ord(A): Type                     { use Eql(A), use Cmp(A), ord }
concept Eql/Lawful(A, use Eql(A)): Prop  { eq, refl }
concept Ord/Lawful(A, use Ord(A)): Prop  { use Eql/Lawful(A), flips, trans, eq, is_lt, is_le }
concept Hash/Key(K): Type                { use Hash(K), use Ord(K), use Ord/Lawful(K), mono }
```

- **An operator's concept holds what the operator calls.** `==` and `!=` call `Eql/eql`, `<` and `<=` call `Cmp/lt` and `Cmp/le`, and `>` and `>=` call them over their operands swapped. `ord` is no operator's, and stands in `Ord` over both, so a premise of `Ord` still gives every operator. A witness of `Eql`, `Cmp` or `Ord` proves nothing.
- **The laws are a proposition.** A `Lawful` concept is declared at `Prop`, as `Eql/Lawful` is, so its sort refuses an operation among the laws: they cannot disagree with what they are about.
- **`C/Lawful` is every law of `C`.** A concept's laws have one name a reader can guess, and a law asked for alone is a proposition named by what it says, as `Ord/Flips` and `Ord/Trans` are.
- **One `Lawful` ties an order's operations.** `Ord/Lawful` proves that `lt` and `le` are what `ord` answers beside the order's own laws, so whatever asks for an order's laws has `<` agree with the order it sorts or keys by.
- **`Hash/Key` is the dictionary a map is built under, and holds the law the map rests on.** A map's type names one dictionary, which it reads encodings through, so `Hash/Key` holds `Hash`, `Ord` and the order's laws as superclasses, with `mono`, which is of both operations and no one concept's law.
- **A type takes a concept where each method means what its type says.** `Flt` takes `Eql` and `Cmp`, IEEE's comparisons, under which a NaN answers false to all but `!=`, and no `Ord`: at a NaN no answer of `ord`'s type is true. A sort of floats names its order, `List/sort_by(xs, Flt/ord)`. `Dyadic` takes `Eql` at its own equality. A composite is ordered through its parts' `ord`, which says where two of them tie, so a list or a struct of floats has `==` and no derived `<`.
- **An operation's witness asks for operations alone.** A container's witness of `Eql`, `Cmp` or `Ord` takes its parts' operations, and its `Lawful` witness takes their laws beside them. A type nested through the container needs its operations before its own laws have a type, since that type names the witness of those operations.
- **A signature names what it reads, and asks for the laws where what it answers cannot be said of the operation alone.** `List/sort` asks for them, as nothing is in order by a comparison that is no order, and the containers ask through `Hash/Key`. `List/sort_by` takes the comparator it is handed and no law. The laws name no dictionary of their own, so a signature that asks for them writes the concept beside them, `use Ord(T), use Ord/Lawful(T)`.
- **Each concept derives under its own `{ .. }`.** A derived `Cmp` reads the `Ord` of its own key, which holds it, so the two are one group whatever the type: `satisfy Cmp(T) { .. } and Ord(T) { .. }`. Were it to build the comparison itself, only a recursive type would need the group, and one that does not recurse would be refused it.
- **A derived `Lawful` is of the operations its key resolves.** Where one computes otherwise than a derivation writes it, the derivation is refused naming the concept, `Eql`, `Cmp` or `Ord`, as a derived `Hash/Key` is. The question is what the operation computes and not how it was declared.

**Rejected.**

- **The laws inside the concept**, as they stand: an operator then exists only where its proofs do. **The laws holding their concept as a superclass**, a second owner of its dictionary, which forks where two of them meet, `Ord` over `Eql` and `Lift` over `Monad`.
- **`ord` beside the laws.** The laws' type names the witness of the operators, so `lt` cannot read `ord` in one group with it and a recursive type has no such order; and the laws, holding an operation, would be part of the identity of each type declared under them.
- **`lt` and `le` left in `Ord`, with `Flt` outside it**: an operator kept from floats by a method it never calls.
- **A total `ord` at `Flt` beside IEEE's `lt` and `le`**, two comparisons that part at a NaN and at the two zeros. Kotlin compares a float by IEEE where its type is known and by a total order in generic code ([Numbers](https://kotlinlang.org/docs/numbers.html)), and Scala deprecated its implicit ordering of `Double` for a choice between two that differ at a NaN ([`Ordering.Double`](https://www.scala-lang.org/api/2.13.7/scala/math/Ordering$$Double$.html)).
- **`ord` answering an `Option(Ordering)`**, Rust's `partial_cmp` with its totality a law: every generic reader of an order takes a case that stands for partial orders alone, where none reads a partial answer. **`ord` taking a proof that the pair is ordered**, as `Div` takes one of its divisor: a container's `ord` then asks its parts for their laws.
- **`Cmp` and `Ord` as siblings under laws of both**: either a law no function asks for, so nothing holds `<` to the order, or a sort that takes operators it does not call.
- **A name for each concept's laws**, as `Hash/Key` has: `Ord/Total` is false of what an order by one field lacks, which is total and ties two values, and `Ord/Linear` beside `Eql/Decides` is a word to learn a concept.
- **`Hash/Key` named `Hash/Lawful`.** It is no proposition over one dictionary, and the law of a hash is another one, that values `==` holds equal hash alike ([`LawfulHashable`](https://lean-lang.org/doc/api/Init/Data/LawfulHashable.html), [`Hash`](https://doc.rust-lang.org/std/hash/trait.Hash.html)), which `Flt` breaks once `==` is IEEE's, its two zeros encoding apart.
- **`Hash/Key` at `Prop`, over `Hash` and `Ord` as parameters.** A proposition holds no dictionary, so each generic signature over a key takes three premises for one and a tuple's key three a field. What it gives is an order a signature names beside its key being the key's own, and no declaration needs one. **`mono` in a proposition of its own beside the bundle** adds a concept only the bundle reads, and a witness a key type.
- **Asking for the laws wherever a theorem about a function takes them**, so that a lemma added about `List/contains` changes its signature. **Asking for what the body reads and no more**, as [Lean's `TreeMap`](https://lean-lang.org/doc/api/Std/Data/TreeMap/Lemmas.html) leaves its laws to most of its lemmas: a sort of what has no order answers a list in none. Rust draws the line drawn here: [`contains`](https://doc.rust-lang.org/std/primitive.slice.html) asks for `PartialEq` and `sort` for `Ord`, its order unspecified where that is not total.
- **`Monad/Lawful` and `Monad/Lift/Lawful` here**: no theorem reads either, and declaring them later changes neither concept ([Sequencing and embedding state their laws](307-sequencing-and-embedding-state-their-laws.md)).

## Stages

Each lands alone, `/std` building and its tests passing between them.

4. **`Flt` and `Dyadic` take their operators.** `Flt` takes `Eql` and `Cmp`, and `Dyadic` `Eql`; a named comparison the operator replaces goes, or stays by a reason its documentation states, as does each comparison by bit pattern, `Toml`'s among them. A float stays no pattern, since a pattern tests a value's identity and IEEE's `==` does not, which is the reason now stated. Check: `a > b` runs at `Flt` as IEEE's, a NaN on either side and the two zeros among its cases; a struct holding a float derives `Eql`, and its laws are refused for want of `Eql/Lawful(Flt)`; and `List/sort` at `Flt` and `<` at a list of floats are each refused for want of `Ord(Flt)`.

## Verification and retirement

Retired once `/std`'s `Cmp` and `Ord` hold operations alone, a law of an order is read through `Ord/Lawful` alone, and `Flt` and `Dyadic` have their operators. [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) for `Cmp` and the rejection it takes back, and [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) for the concepts that derive and what a derived law is of. `curios-prelude-build/README.md` is restated for an `Ord` that holds no law and a sort that asks for them; `documentation/language.md` for all of it, in *Operators*, *Concept declarations*, *Witness declarations*, *Derived witnesses*, *Superclass fields in literals* and *Character and string dispatch*; and the documentation of `Flt`, at its module line in `curios-prelude-build/std/lib.crs` and at `Flt/ord`, for a type that has `==` and no `Ord`.
