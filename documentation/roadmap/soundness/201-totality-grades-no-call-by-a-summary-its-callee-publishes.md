# Totality grades no call by a summary its callee publishes

Both checkers carry a rule that nothing in the library, its tests or the corpus's programs needs beyond three laws no declaration uses: each definition publishes how it applies its function parameters, and a recursion that hands itself to another definition is graded by what that one publishes ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). The rule is the most intricate part of the walk the certifier trusts, and seven of the totality part's twelve tickets stood in it (`xboard/tickets/totality/`). Removing it takes the summary's parts, field paths and handing out of the trusted base and keeps the list operations' own rule.

**Its next step is stage 1, three decisions put to the user before anything is built.**

## What is wrong today

Each answer below was taken at `abe55fba0`, in a scratch tree whose two checkers read a published summary only of a definition under `/sys`.

- **Three laws and two tests are all that rest on the rule.** `/std` stops at five places, each an equality through a list: `Eql/Lawful(Json)` and `Eql/Lawful(Html)` are no longer derived, `Eql/Lawful(Toml)` is refused where it refutes a case, `==` no longer reducing there (`curios-prelude-build/std/Toml.crs`), and one test each of `Json` and `Toml` asks a type to decide `==` (`_two_documents_are_equal_in_a_type`). Each of the three `Eql` witnesses hands itself to `List`'s, Toml's to `Map`'s too, and is kept folded once that recursion is not known to descend.
- **Nothing else needs it.** With those three laws and two tests taken out, `/std` elaborates and certifies, its tests pass, each of the 32 programs under `programs/` checks, and the pages `curios document --std` writes state `total` and `partial` of the same `let`s as before. No declaration of `/std` or of `programs/` uses one of the three laws.
- **Not known: which witnesses turn partial.** No command states a witness's totality, so the witnesses the removal leaves partial beyond the three `Eql`s are not listed; nothing above needs one total. The papers were not checked.
- **The list operations state their rule through the summary.** `/sys/List/map` and `/sys/List/fold` are definitions over `Intrinsic::ListMap` and `Intrinsic::ListFold`, whose walk records the function operand as applied below the list (`element_applied`, `curios-analysis/src/totality.rs`), and a caller reads that as it reads any summary. With `/sys`'s summaries unread too, `/std/Map/internal/Node/map` is kept folded and three lemmas about it are refused.
- **Where the rule lives.** `Applications` and its parts (`curios-core/src/call_matrix.rs`); `handed`, `handed_within`, `Applied` and `binder_bounds` (`curios-analysis/src/totality/grade.rs`); `handed_member` and the definitions a field holds (`curios-analysis/src/totality/part.rs`); the summarizing walk of `curios-analysis/src/totality.rs`; and the certifier's recorder, `handed_to`, `record_handed` and `assume_handed` among it (`curios-cert/src/certifier/calls.rs`).

## What the removal gives up

A recursion through a definition that is no list operation is no longer known to descend: a tree's through `/std/List/any` over its children, a witness's through `List`'s or `Map`'s. Its definition is partial, so no type unfolds it and no law is stated of it; it still runs. A traversal written out over a list's own cases descends as any match does, and one through `map` or `fold` as today. A recursion through an abstract container, `Map`'s, has no such spelling. Agda and Idris 2 grade this way and Rocq inlines the callee in its kernel; Isabelle and Lean 4 keep the fact as a theorem a function, checked outside their kernels, which is the form the capability would return in.

## Stage 1: three decisions

- **How the list operations keep their rule.** Recommended: a call of a definition whose body is a list operation over its own parameters is graded as the operation, the fact read off the body where the call is met and published nowhere. The alternatives are a published summary of that one row and nothing else, which keeps `Applications` in a stored unit for two definitions, and the two rows known by their registry slots, which reads a definition's kind off its name where the tree reads it off its body.
- **How far the removal goes.** Recommended: every published summary goes. The alternative keeps the first rung, a parameter applied in the definition's own body or handed on at its own place to its own group, so a recursion through `/std/List/any` stays total, at the cost of a published fact and its reading at each call; nothing in `/std` or `programs/` asks for it.
- **What becomes of the three laws.** Recommended: they are deleted, `Json`, `Html` and `Toml` keeping `Eql`, and the two tests are restated as tests that run. The alternative has the derivation write a list's traversal out for a nested type, so `Json` and `Html` keep a derived law, and deletes Toml's, which goes through `Map`.

## Stage 2: the library leaves the rule

The three laws and the two tests go as stage 1 decides, the rule still standing. The witnesses the removal leaves partial are listed by a scratch build that prints each verdict the two builds give apart, and each is named in the commit that moves it.

**Check.** `/std` builds and its tests pass under a compiler that reads no summary outside `/sys`.

## Stage 3: the rule leaves both checkers

Neither checker publishes or reads a summary; the list operations are graded as stage 1 decides; the code the last bullet of *What is wrong today* names is deleted, with `Applications` out of a stored unit; [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) is restated without it.

**Check.** The seven tickets' programs are refused by both checkers, the board's report unchanged; `curios-analysis`'s, `curios-cert`'s and `curios-elab`'s tests; `/std`'s tests; each program of `programs/` checks.

## Retirement

The decision states the rule as it stands, and this file is deleted.
