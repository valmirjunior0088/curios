# Sequencing and embedding state their laws

**Not refined yet.** This specification reserves the laws of `/std/ops/Monad` and of `/std/ops/Monad/Lift`, each a concept at `Prop` over the dictionary it is about, as `Eql`'s and `Ord`'s are, `Eql/Lawful` and `Ord/Lawful` ([`/std` is laid out by purity, subject and kind](../../../curios-prelude-build/README.md#std-is-laid-out-by-purity-subject-and-kind)). It waits for a theorem that reads one. Until then it costs nothing to wait: the laws stand apart from the operations, so declaring them changes neither concept and no witness of either.

## What is missing today

- `Monad` states no identity and no associativity, and `Monad/Lift` does not state that an embedding keeps `pure` and `bind`. No declaration of `/std` states or reads such a law.
- [A fallible operation returns `Try`, and `!` lifts along declared edges](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) has each declared edge owe being a monad morphism, which its author answers for.

## Known

- Of `/std`'s nine witnesses of `Monad`, the two identities and associativity are proved at `Option` and `Result` by cases, at `List` by five lemmas over `fold`, and at `State` by `Eq/refl()`, as they are at a struct over it of `Flt/Env`'s shape.
- `Parse` and `Try`, shown on replicas, prove the left identity. Their right identity is refused, and proved from a hypothesis of function extensionality, which the theory does not have.
- `Test` proves none: `Test/bind`'s recursion does not descend, so no type unfolds it. `Io` proves none, a closed instance included, its `pure` and `bind` being inert as [Effects are descriptions, and the carrier has no eliminator](../../design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md) decides.
- So `!` cannot ask for the laws of its region's monad: it would be refused in every `Io` region.
- Of the embeddings, `Result` into `Try` keeps `bind` by the base monad's left identity alone, shown on a replica. `Io` into `Test` does not keep `pure` as an equation, also on a replica: the lift of a `pure` is a `perform` and the test's own `pure` a `success`, which run alike and are two values.

## Open

- Which equality the laws of a monad that describes effects are stated in. `Eq` tells apart two descriptions that run alike, and [interaction trees](https://arxiv.org/abs/1906.00046) state their equations up to a weak bisimulation.
- What an extensionality of functions would cost the theory, which `Parse`'s and `Try`'s right identities need. [Botta, Brede, Jansson and Richter](https://arxiv.org/abs/2008.02123) prove monad laws generically without one, through a principle of preserving extensional equality.

## Verification and retirement

Refined when a theorem reads a law, at the monads that theorem is about. Retired once those monads prove the law and the theorem reads it.
