# A read that holds in one arm is stated as that arm's

**A bug.** A program both checkers accept stops the build with a panic of the compiler. A value whose type an arm decides, `x: At(b)` where `At(b)` is a pair at `false` and an `Option` at `true`, is read in each arm by a projection that is right in that arm and wrong in every other, and nothing in Curios/ANF or Curios/CPS says which arm a read belongs to. A pass that moves a read, copies a function or puts a value in a variable's place has to know the rule by itself, and seven have not: six in `curios-cps`, each settled where it stood, and `specialize_literal_spines` in `curios-anf`, which copies a function for a literal, keeps the arm that reads the literal as the other type, and leaves a module `curios-cps`'s verifier refuses, "was built as … but is read as a structural tuple". No run reaches such an arm, so nothing is answered wrong: the build ends.

**Not refined yet.** Its next step is a bounded investigation, the count under *Open*, which says whether the mark below costs anything in a real program. The user approved a prototype of the design on 2026-12-14, nothing of which lands before that count is read. The entry of [compilation's findings](000-findings.md) on the copied function keeps the fix that stops the panic where it is met, and this file holds the cause.

## What is wrong today

- **A function copied for a literal keeps an arm that reads the literal as another type.** Seen at `a663a9223`: over `let walk(n: Nat, b: Bool, x: At(b)) -> Nat`, which matches `n`, then `b`, and calls itself with `false` and a pair from the `true` arm and with `true` and an `Option` from the other, the call `walk(List/length(args), true, Option/some(2))` ends the build at the lowering. `specialize_literal_spines` (`curios-anf/src/optimize/evaluate/spine.rs`) copies `walk` with `x` bound to `some(2)` and leaves `b` a parameter, so the copy holds the `false` arm, which reads the two fields of a pair off an `Option`; `reduce_block` folds a read of the literal where it is of the literal's own kind and passes over any other.
- **Six passes of `curios-cps` met the same read**, each a conclusion drawn from a use or a use moved out of the branch its type holds on, the last settled by `a663a9223` (`misread`, `curios-cps/src/optimize/shrink.rs`). Each fix is a rule one pass now keeps; the seventh pass is in another crate and keeps none.
- **What knows is erasure, and it says nothing.** Since `47bd0d017` the certifier and erasure enter an arm by one function (`curios-cert/src/certifier/infer/arm.rs`), under which a local's type reduces to the head its reads are of. Erasure writes those reads and drops the fact that each holds under that arm alone.

## How peers answer it

- **HotSpot's C2** has met it as a load that floats above the check that made it valid, a crash each time and a fix each time for the pass that moved it: at the creation of pre, main and post loops ([JDK-8237859](https://bugs.openjdk.org/browse/JDK-8237859)), at loop peeling ([JDK-8270544](https://bugs.openjdk.org/browse/JDK-8270544)), and at loop unswitching and the cloning of a loop's body ([JDK-8323274](https://mail.openjdk.org/pipermail/hotspot-compiler-dev/2024-February/072711.html)). Its remedy is the one it started from: the load is tied by an edge to the check it depends on, and each fix restores the edge a pass dropped.
- **GHC** keeps the evidence that a type is what a branch says as a value the branch binds: a use at that type reads the evidence, so it stands under the `case` that bound it, and the one such `case` the optimizer may float is never floated outside a conditional unless its scrutinee is evaluated already ([`unsafeEqualityProof`](https://hackage.haskell.org/package/ghc-internal-9.1401.0/src/src/GHC/Internal/Unsafe/Coerce.hs)).
- **To adopt:** GHC's, the dependence stated as a binding whose scope is the arm, which the verifiers of both languages already hold; and from HotSpot's history the reason: a rule each pass keeps by itself is broken by the next pass written.

## The design

- **A value whose type its binder leaves undecided is unsettled.** A local whose type is stuck where it is bound, its head a match or a call on a value, is stated so on the value erasure writes for it.
- **An arm that decides the type states the value again.** Where the arm's entry reduces the type to a head, erasure writes `settled(v, shape)` in the arm's block and binds the local to it there, so every read at that shape is of the settled value.
- **Three things hold it, one of them new.** The scope of the settled value is its arm, and both verifiers refuse a use outside its scope today. A verifier's rule, new: an operand read at a representation other than a reference is never an unsettled value. And `settled` is pinned to its block where a pass asks what it may move or speculate, since the value it reads is in scope above the arm.
- **The rule each pass kept becomes one fold.** `settled` of a construction of another kind in sight is an arm no run takes, which is `Unreachable`: `misread` and the six fixes before it are restated as it, and the copy that started this folds its dead arm away.

## Open

- **The count.** Over `/std`, `programs/` and the corpus, by a counter in erasure where a binder's type is stated: the binders that are unsettled, and the arms that would write a `settled`. Near none, the mark costs nothing where a program runs and the design stands as written. Otherwise what it costs the optimizers is read next: a `settled` between a value and its read, at each pass that looks through an alias.
- **What a `settled` is past the last optimizer.** An alias, emitted as nothing; to be shown on the emitted module of the program above and its twin over a record.
- **Whether the unsettled state is a type's or a value's in Curios/ANF.** A flag on the value is the smallest; a type the verifier reads is what the rule is about.

## Stages

Stated once the count is read.

## Verification and retirement

The program above and its twin over a record build and run; a pass that takes a read out of its arm is refused by the verifier of its language, shown by a test that writes such a module by hand; `misread` and the six fixes it follows are one fold. The READMEs of `curios-erase`, `curios-anf` and `curios-cps` state the mark and the rule, and this file is deleted.
