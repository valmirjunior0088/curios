# No nesting ends the compiler without a word

**What breaks today.** A program nested some thousands deep ends the compiler by a segmentation fault or an abort, with no report, and in a page a literal of a thousand computed elements ends it by the engine's `RangeError`. [Depth is bought with stack, not with hand-rolled frames](../../design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md) has every walk over depth a datum gives recurse inside `curios_common::recurse`, and nothing holds a walk to it: each bracket stands where a crash pointed, so the next walk written without one is found by the next crash. Instead one test takes every form that nests through every stage at a depth no unbracketed walk survives, and a build that cannot grow a stack refuses in words.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **Five forms end `curios check` at 20,000 levels.** With the compiler built from `bcfc4fdac`, tuples, tuple types, `List(…)` types, arrows and lambdas nested 20,000 deep each end in a segmentation fault, where 2,000 levels of each are checked and run. Parentheses, calls of one function, a sum of 20,001 terms, a list of 20,001 elements and a body of 20,000 `let`s are read at that size.
- **Six walks take no room**, each traced from a crash: the parser, over an arrow's result (`curios-surface/src/parse/expr.rs`); a match pattern's derived `Clone` (`curios-surface/src/term.rs`); `read_under`, over a tuple type and over a list's element (`curios-elab/src/convert/sort.rs`); `shape`, which gives a tuple its type (`curios-elab/src/typing.rs`); the certifier's `check`, which enters a lambda's body through `check_lambda` and never passes the bracket `infer` stands in (`curios-cert/src/certifier/infer.rs`); and the optimizer's evaluator, where `force_toplevel` forces a chain of appends a level an element, so a byte literal of 10,001 elements that are no constants ends `curios wonder --stage cps-optm` in "stack overflow" (`curios-anf/src/optimize/evaluate/interpret.rs`).
- **The bracket buys nothing in a page.** `recurse` is `stacker::maybe_grow`, and a `wasm32` build has no stack to grow. Under Node 26 at its default stack the page's compiler compiles a `List(Nat)` literal of 1,000 computed elements and ends in "RangeError: Maximum call stack size exceeded" at 2,000, and a byte literal of 20 such elements at 1,000, where the native compiler builds both at 10,000: seen on the branch `engine-limits` at `8fa9d4b3c`, in frames that branch does not touch, and not run again at `main`. The decision says nothing of `wasm32`.
- **Each crate tests the depths its author thought of.** `a_deep_module_verifies_without_native_stack`, `a_level_at_the_bottom_of_a_deep_payload_is_found_on_the_default_stack` and their like each hold one walk, and none takes a form the grammar nests through the stages after the one it was written in.
- **Nothing catches the fault**, so an editor loses its server to a file a generator wrote.

## Settled

- **The rule is the decision's and stays**: a walk over depth recurses inside the bracket, and no nesting limit is stated, which the decision rejects for making a program's acceptance follow the host's stack.
- **What holds a walk to it is a test.** One test of `curios/src/tests/`, where programs that cross stages go, takes each form of a table through `check` and through the module the pipeline emits, on a test's thread, at a depth an unbracketed walk does not survive there. The table holds what nests and what a later stage turns into depth: a literal whose elements are no constants, a body of `let`s, a chain of calls. A form it cannot yet take at that depth, for a cost that is filed, is listed in it under that entry and taken at the depth the cost allows.
- **The room is taken where the test stops**, the six walks above first.
- **The encoder's recursion is not this specification's.** It is the entry "The encoder of a module recurses over its blocks with no room taken", which the session carrying [An emitted module keeps to the limits its engines state](100-an-emitted-module-keeps-to-the-limits-its-engines-state.md) has taken.

## Open

- **How the table is held to the grammar.** Written by hand from the forms `documentation/language.md` states, a new form is missing from it until someone adds it, which is today's gap one level up. A function over the surface tree's node kinds with an arm to each and no catch-all would refuse to compile until the sweep says how a new kind nests; whether the tree's kinds are few enough to enumerate so is not read yet.
- **What the bracket does where no stack can be grown.** Counting levels and refusing at a figure states a limit the decision rejects, and the figure differs by engine. Letting the engine's fault through to the page's harness, which reports it as a refusal and starts the compiler again, states none, and loses whatever the compiler held. Which one, and whether the fault leaves the instance usable, is not tried.
- **The depth of the sweep.** A test's thread has 2 MiB where the faults above were seen under 8 MiB, so a lower depth should stop the same walks; the least depth that stops each of the six is not measured.

## What it does not reach

Time. With the same compiler a body of 20,000 `let`s is checked in 47 s where 2,000 take under one, nested `match`es pass a limit of 60 s at 20,000, and two costs of a nesting are filed in this area's findings: a numeral at the centre of a nested literal, and a term whose type nests as deep as it does. The sweep runs at a depth those allow and states which forms it took lower for them.

## Stages

1. **The sweep, and the room it finds missing.** The test is written over the table, and the bracket is taken at each walk it stops in, the six named first; each stage's entry point that stands on a thread's own stack takes its first segment through `grown`. **Check.** The sweep passes on a test's thread; none of the five forms ends in a fault at 20,000 levels on the command line, whatever time it takes; the byte literal of 10,001 computed elements is compiled.
2. **A page refuses in words.** The second point under *Open* is settled, by the two literals above compiled in a page with the bracket's calls counted, which shows whether the cause is the one read. **Check.** A literal the page's compiler cannot take ends in a report that names the nesting, and the next program handed to that page compiles.

## Verification and retirement

Verified by the sweep, which fails for any form taken through a walk with no bracket. Retired with the decision stating what holds a walk to it and what a build that cannot grow a stack does, and with `.claude/rules/rust.md`'s sentence on walks naming the test.
