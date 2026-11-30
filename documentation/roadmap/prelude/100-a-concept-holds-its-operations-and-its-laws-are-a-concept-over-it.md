# A concept holds its operations, and its laws are a concept over it

`==` and `<` answer wherever a type states its comparison, IEEE's at `Flt` among them, and what a proof, a sort or a map rests on is asked of the types that proved it. A type takes an operator by writing the operation alone, where Rust's `PartialEq` and `PartialOrd` put it, and the laws are a proposition about that dictionary, proved where its witness is declared, so what Rust's `Eq` and `Ord` promise is checked. The laws are stated over the dictionary they are about, which [a concept may take as a parameter](../../design/surface/concepts-resolve-with-global-coherence.md), and hold no copy of it. Its first two stages are ready, taken in order.

## What is missing today

- `Eql` holds `eql` beside its laws `eq` and `refl` (`curios-prelude-build/std/ops.crs`), and `Ord` holds `ord`, `lt` and `le` beside `flips`, `trans`, `eq`, `is_lt` and `is_le` (`curios-prelude-build/std/ops/Ord.crs`), so a witness is its operations with their proofs or it is refused: `satisfy Ord(Task)` writing the three operations of an order by one field is a `method count mismatch`, ``missing: `flips`, `trans`, `eq`, `is_lt`, `is_le` ``.
- A type whose comparison cannot prove them has no operator and names a function: `Flt` its `Flt/eql`, `Flt/lt` and `Flt/le`, `/std/Flt/internal/Dyadic` its `eql`, which holds two representations of one number equal, and an order by one field, whose tie is no equation, a comparator handed to `List/sort_by`. A type whose proofs are yet to be written has none until they are.
- `Ord` does two jobs: `<` and `<=` call `lt` and `le`, and `ord` answers one of three at every pair, which no operator calls. IEEE's comparisons have the first and not the second, so holding both keeps `<` from `Flt`.

## Known

- At `85a18f597`, `/std` declares 82 witnesses of `Eql`, 58 of them derived, and 33 of `Ord`, 12 derived, each proving its laws. It calls `Ord/ord` 490 times, 437 of them in `curios-prelude-build/std/tuple.crs`.
- What reads the laws: the procedure that proves a bound, which crosses a decided equality to its equation by `Eql/eq` (`curios-elab/src/entailment.rs`); the derivations, which write each law beside its method (`curios-elab/src/derive.rs`, over `EqlSyntax` and `OrdLaws`); `Hash/Key`, whose `mono` is stated over `Ord/ord` and whose order lemmas read `Ord/flips` and `Ord/eq`; and the theorems of `List/sort`, `Map` and `Set`. `is_lt` and `is_le` are read by the witnesses that forward them alone, `Char`'s, `Byte`'s and `Str/At`'s.
- A concept may be declared at `Prop`, and none of `/std` is, nor is one any test accepts: what tests hold is the refusal of a field that is no proof. Declared so, laws resolve, take the laws beneath them as a superclass and are bundled beside their dictionary as they do at `Type`, and an operation among them is refused, "every field of a `Prop` concept is a proposition".
- The laws of a recursive type and of one nested through a container, `node(Nat, List(Rose))`, are proved by witnesses of their own, shown of reflexivity.
- A group of two witnesses, one the other's superclass and its method read off the other's at its own key, descends, the slot storing its member ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)), so a law that the one is read off the other is proved: over a structure, over a container under a premise, and over a recursive type and one nested through the container, by either witness's method (`curios`'s `tests::rules::totality_stored_witness`). A derived `Cmp` reads `Ord/ord` so.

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
- **The laws are a proposition.** A `Lawful` concept is declared at `Prop`, so its sort refuses an operation among the laws: they cannot disagree with what they are about. These are the library's first concepts at `Prop`, and its example of one.
- **One `Lawful` ties an order's operations.** `Ord/Lawful` proves that `lt` and `le` are what `ord` answers beside the order's own laws, so whatever asks for an order's laws has `<` agree with the order it sorts or keys by.
- **A type takes a concept where each method means what its type says.** `Flt` takes `Eql` and `Cmp`, IEEE's comparisons, under which a NaN answers false to all but `!=`, and no `Ord`: at a NaN no answer of `ord`'s type is true. A sort of floats names its order, `List/sort_by(xs, Flt/ord)`. `Dyadic` takes `Eql` at its own equality. A composite is ordered through its parts' `ord`, which says where two of them tie, so a list or a struct of floats has `==` and no derived `<`.
- **An operation's witness asks for operations alone.** A container's witness of `Eql`, `Cmp` or `Ord` takes its parts' operations, and its `Lawful` witness takes their laws beside them. A type nested through the container needs its operations before its own laws have a type, since that type names the witness of those operations.
- **A signature names what it reads, and asks for the laws where what it answers cannot be said of the operation alone.** `List/sort` asks for them, as nothing is in order by a comparison that is no order, and the containers ask through `Hash/Key`. `List/contains`, `List/index_of`, `List/eql`, `Test/equal` and `Tui/Focus/holds` take the operation, their documentation stated of `==`: whether some element `==` `x`, not whether `x` is an element. `List/sort_by` takes the comparator it is handed and no law. The laws name no dictionary of their own, so a signature that asks for them writes the concept beside them, `use Ord(T), use Ord/Lawful(T)`.
- **The elaborator asks the laws where it asked the concept.** The crossing from `Holds(a == b)` to `Eq()(a, b)` resolves `Eql/Lawful` at the dictionary the `==` resolved, and is refused by that name where none stands. Each concept derives under its own `{ .. }`, and a derived `Cmp` reads the `Ord` of its own key, which holds it, so the two are one group: `satisfy Cmp(T) { .. } and Ord(T) { .. }`.

**Rejected.**

- **The laws inside the concept**, as they stand: an operator then exists only where its proofs do. **The laws holding their concept as a superclass**, a second owner of its dictionary, which forks where two of them meet, `Ord` over `Eql` and `Lift` over `Monad`.
- **`ord` beside the laws.** The laws' type names the witness of the operators, so `lt` cannot read `ord` in one group with it and a recursive type has no such order; and the laws, holding an operation, would be part of the identity of each type declared under them.
- **`lt` and `le` left in `Ord`, with `Flt` outside it**: an operator kept from floats by a method it never calls.
- **A total `ord` at `Flt` beside IEEE's `lt` and `le`**, two comparisons that part at a NaN and at the two zeros. Kotlin compares a float by IEEE where its type is known and by a total order in generic code ([Numbers](https://kotlinlang.org/docs/numbers.html)), and Scala deprecated its implicit ordering of `Double` for a choice between two that differ at a NaN ([`Ordering.Double`](https://www.scala-lang.org/api/2.13.7/scala/math/Ordering$$Double$.html)).
- **`ord` answering an `Option(Ordering)`**, Rust's `partial_cmp` with its totality a law: every generic reader of an order takes a case that stands for partial orders alone, where none reads a partial answer. **`ord` taking a proof that the pair is ordered**, as `Div` takes one of its divisor: a container's `ord` then asks its parts for their laws.
- **`Cmp` and `Ord` as siblings under laws of both**: either a law no function asks for, so nothing holds `<` to the order, or a sort that takes operators it does not call.
- **Asking for the laws wherever a theorem about a function takes them**, so that a lemma added about `List/contains` changes its signature. **Asking for what the body reads and no more**, as [Lean's `TreeMap`](https://lean-lang.org/doc/api/Std/Data/TreeMap/Lemmas.html) leaves its laws to most of its lemmas: a sort of what has no order answers a list in none. Rust draws the line drawn here: [`contains`](https://doc.rust-lang.org/std/primitive.slice.html) asks for `PartialEq` and `sort` for `Ord`, its order unspecified where that is not total.
- **`Monad/Lawful` and `Monad/Lift/Lawful` here**: no theorem reads either, and declaring them later changes neither concept ([Sequencing and embedding state their laws](307-sequencing-and-embedding-state-their-laws.md)).

## What it takes back

`3141286d1` folded `Cmp` into `Ord`, and [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) rejects a comparison concept beneath `Ord` for three reasons. That no derivation writes its witness ends with the second stage, and a `<=` with no law at `Flt` is what is now wanted. The third stands: an ordered type that proves its laws takes five witnesses, where it takes two today.

## Stages

Each lands alone, `/std` building and its tests passing between them.

1. **`Eql`'s laws are `Eql/Lawful`.** `Eql` holds `eql` and `Eql/Lawful` its two laws at `Prop`; each witness of `/std` gains its laws' witness; `Eql/Lawful` derives; the crossing and the registry read it; `Ord` takes it beside `Eql` until the second stage; and each declaration that states or reads a law of `Eql` takes both premises, the functions that take the operation documented by `==`. Check: `/std` builds with every equation it discharged still discharged; a witness writing `eql` alone elaborates, its `==` runs, and a crossing at it is refused naming `Eql/Lawful`; and a concept at `Prop` is held by tests where it resolves, is a superclass and is bundled beside its dictionary, and by one that it leaves nothing at run time, as `documentation/language.md` states.
2. **`Cmp` stands beneath `Ord`, and `Ord`'s laws are `Ord/Lawful`**. The operators' rows read `Cmp`, `Cmp` and `Ord/Lawful` derive, `Hash/Key` takes `Ord/Lawful` as its superclass with its derivation proving `mono` over a derived one, and `List/sort` asks for the laws. Check: `/std` builds; a derived `Cmp` and `Ord` in one group have their laws derived, at a recursive type and at a nested one; an `Ord(Task)` by one field elaborates with its `Cmp` and its `<` runs, while `List/sort` at it is refused for want of `Ord/Lawful(Task)` and `Map(Task, V)` for want of `Hash/Key(Task)`.
3. **`Flt` and `Dyadic` take their operators.** `Flt` takes `Eql` and `Cmp`, and `Dyadic` `Eql`; a named comparison the operator replaces goes, or stays by a reason its documentation states. Check: `a > b` runs at `Flt` as IEEE's, a NaN on either side and the two zeros among its cases; a struct holding a float derives `Eql`; and `List/sort` at `Flt` and `<` at a list of floats are each refused for want of `Ord(Flt)`.

## Verification and retirement

Retired once `/std`'s `Eql`, `Cmp` and `Ord` hold operations alone and a law of either is read through its `Lawful` alone. [Equality is decided where a decider exists and is `Eq` everywhere, joined by one law](../../design/theory/equality-is-decided-where-a-decider-exists-and-is-eq-everywhere-joined-by-one-law.md) is restated for a decider that may prove no law, [Syntax forms are closed, semantics extend by witness](../../design/surface/syntax-forms-are-closed-semantics-extend-by-witness.md) for `Cmp` and the rejection it takes back, [A witness body may be written by the compiler](../../design/surface/a-witness-body-may-be-written-by-the-compiler.md) for the concepts that derive, `curios-prelude-build/README.md` for what a concept carries and which functions ask for laws, and `documentation/language.md`'s *Operators*, *Concept declarations* and *Derived witnesses* for all of it.
