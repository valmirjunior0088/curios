# A recursion that does not end answers a type that has a value

A proof about what a function answers holds only if there is an answer to speak of. Erasure deletes a proof without running it, so where the function never returns, the program goes on and acts on what the proof claimed. A recursion not shown to end answers a type of which the certifier builds a value, or is refused where it is defined ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)), so whatever a proof concludes of a function a program can hand it holds of one that returns. Both checkers still read each proof for where it takes apart what a function no checker judged answers, and refuse it there: the reading the rule replaces, which this specification takes out.

**What changed.** The rule was adopted on 2026-12-15 and landed as stage 1, reopening the choice of 2026-12-03 that a type is asked to have a value where a proof relies on it. A hunt over the rule is a [charter](000-charters.md), and the specification retires on its own checks.

## What is wrong today

The reading refuses proofs that are harmless. Under `f: (A) -> A` and `x: A`, `law(f(x))` is refused where `law(x)` is accepted, though `x` shows that `A` has a value for `f(x)` to stand for. So a theorem over `/std/ops`'s `Semiring`, `Ring`, `OrderedSemiring` or `OrderedRing` cites a law at a variable alone, `add_zero(x + y)` being refused, and nothing past the laws themselves is proved of every carrier.

It keeps out nothing the rule does not. Some two dozen programs took apart what a recursion at `Never`, a structure nothing builds, would answer, each in a spelling the reading did not recognise; each is now refused at the recursion it hands on, `curios`'s `tests::rules::totality_no_value` holding one of each kind.

## The design

**What leaves.** The reading of proofs, `curios-analysis/src/obtain.rs`, 1,081 lines with their comments; what each definition publishes for it, `Obtains`; what each checker's typing notes of every local a proof applies, `LocalHead`; and `known_inhabited`, which the built value replaces. That a proof reaches no recursion not shown to end stays as it is.

## What it costs

- **Nothing in the library or the programs.** Read at `c4cccdca8` in this specification's worktree, the rule in the certifier and the reading of proofs turned off in both checkers: `/std` checks, and so does each of the 32 programs under `programs/`. The soundness board admits none of its 22 tickets.
- **Tests.** The reading's leaving moves 30 tests of the four crates that hold the checkers and `curios`'s rules. Each program still refused is refused at its loop, and each admitted holds none, its lemma true of every function that returns.

## What was tried instead

**Repairing the reading.** A prototype gave it three grades, a value, a value some of whose parts may be none, and no value, and published a grade for each parameter of each definition. Each of its eight versions refused the forging programs known by then, and the next round turned up another spelling. A step added to keep two harmless proofs let a forgery through and was taken out. The last version did not build `/std`, two true lemmas of `Map` being refused. It makes the most intricate reading of the trusted base larger, and it is complete only if every spelling has been thought of.

## Peers

Lean asks the same at the definition: a `partial def` compiles only where its type is shown inhabited by an instance, a term the kernel types, and is an opaque constant afterwards ([reference](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)). PVS asks that a type have a value before a constant of it is declared, the existence condition of its type checker ([PVS language reference](https://pvs.csl.sri.com/doc/pvs-language-reference.pdf)). Zombie keeps the two halves of the language apart by a mark on each judgment, and refuses a proof the application of a function that may not return ([Casinghino, Sjöberg and Weirich](https://www.seas.upenn.edu/~sweirich/papers/popl14-trellys.pdf)), which is the reading this specification takes out. [Pédrot and Tabareau](https://dl.acm.org/doi/10.1145/3371126) show why the two cannot simply be mixed: an effect a proof can observe, substitution and dependent elimination together are inconsistent, non-termination their first example.

## Stages

### Stage 2: the reading of proofs leaves

`obtain.rs`, `Obtains`, `LocalHead` and `known_inhabited` are deleted from both checkers and from a stored unit, and [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md), [`curios-cert`'s README](../../../curios-cert/README.md), [`curios-analysis`'s README](../../../curios-analysis/README.md) and `documentation/language.md` are restated. The charters on the reading go.

**Check.** The board's report unchanged but for the rule a ticket is refused by; the harmless proofs above accepted, as tests: `law(f(x))`, and `add_zero(x + y)` of a concept at `Prop` over a handed `Add`; the suites on totality, each test that moves read by itself and named in the commit; a stored unit differs by what a definition no longer files, and the verdicts and the modules emitted for `/std` and `programs/` do not.

## Verification and retirement

Stage 2's checks hold. The specification is then deleted, and the charter filed at stage 1 holds the hunt over the rule.
