# An arm's body is lowered once, and typed for each of its alternatives

An arm of a `match` may write several alternatives, and arms inside one another multiply: two at each level double what is written out for them. Nothing bounds it, so past some eighteen levels the compiler takes the machine's memory and reports nothing. Nobody is known to meet it, the deepest such nest of `/std` being two, so what this removes is a cost. **Its next step is a delivery**, the first stage.

## What is wrong today

- **A nest ends in the machine's memory.** Run on 2026-12-27 by `check`, over `induct Tree: Type | leaf() | left(Tree) | right(Tree) end` and a nest of `match x0 | left(x1) | right(x1) => … | leaf() => 0 end`: 10 levels take 0.6 s, 12 take 2.6 s, 14 take 10.7 s and 0.26 GB, 16 take 51 s and 0.74 GB. One of 20 had not ended after 45 s under 8 GB. The same matches as functions, one a level, cost a constant each.
- **The copies are the lowering's.** `arm` (`curios-module/src/into_core/lowerer/match_compile.rs`) lowers an arm's guards and body again for each alternative, so an `Arm` holds a `Row` for each, with a body of its own (`curios-surface/src/lowered/matrix.rs`), and `executed` (`curios-pipeline/src/compile.rs`) rewrites each of them apart.
- **The budget does not end it.** Elaborating a term charges nothing on entry; its reductions and conversions pay alone. The nest of 10 is accepted at some 12,000 units, so by doubling one of 20 fits in the 30 million a declaration may spend.

## Known

- **Typed apart is the decision, and stays.** [Patterns are compiled where their types are known](../../design/surface/patterns-are-compiled-where-their-types-are-known.md) types each alternative under its own cases, since a proof may hold case by case, and rejects both typing an arm once and one body for the alternatives whose cases it does not need.
- **Lowered apart was for a reason that has moved.** The decision gives one: a metavariable lowering minted once would be typed in the second alternative under the first's solutions. Since 2026-12-05 lowering mints none: it writes a numbered key (`HoleKey`), and the elaborator mints one metavariable for each key as a declaration's attempt opens (`curios-elab/src/context/opening.rs`). The hazard stands where a key is opened, and no longer where it is written.
- **Little differs between two lowerings of one body**: the keys of its holes and goals, the order its pattern's binders are closed over in, where those binders are written, and whether each is read, which a lint asks. Its sorts, its extents and the places of the binders within it are the same in every copy.
- **Lean does what this proposes.** Each alternative keeps the arm's right-hand side as the one syntax (`expandMatchAlt`, `Lean/Elab/BindersUtil.lean`), and every term elaborated is charged to `maxHeartbeats`, a setting. Rocq writes the right-hand side out for each pattern, as Curios does. Rust types an arm once, which the decision rejects.

## Settled

- **An arm holds its guards and its body once**, beside its alternatives, each a pattern with its binders. One node shared by today's rows is not enough: `executed` rewrites each row's body, and would write the copies out again.
- **The body's keys are opened as each alternative is entered**, those of a match inside it included, and not with the rest of the declaration. Its sorts are minted with the declaration's, in the order they are written.
- **The declaration's budget is what ends a nest.** Entering an alternative's body charges what opening it builds, by the prices of `curios-core/src/cost.rs`. `--budget` moves where that is, and the report is the one a spent budget has.

## Weighed and left

- **A limit on how many times a body is written out.** It would refuse at once, by a number chosen by judgment beside the budget, and leave the copies where they are.
- **A budget charged as the lowering copies.** `curios-module` holds none, a lowered module is stored, so what is stored would rest on `--budget`, and a nest would be refused for copies nobody needs.

## Open

- Whether anything elaborates one body twice and relies on meeting the same metavariables: `region_sequencing` elaborates an action a second time, for a report.
- What the certifier and erasure take for a nest the budget still admits, since each receives a typed copy for each alternative, as today.

## Stages

1. **The body once.** An `Arm` holds its guards and body beside its alternatives, and the elaborator opens the body's keys as it enters each. The decision's "Each alternative is lowered apart" and its "lowered once for each" are restated. **Check.** `/std`'s elaborated digests do not move, and no program of the suites is newly accepted or refused. An arm whose implicit is solved otherwise under each of its alternatives is accepted, and is refused where the keys are opened once. What is lowered for the nest grows by a constant a level.
2. **The charge.** Entering an alternative's body is charged. **Check.** The nest of 20 is refused by a spent budget, whose report names `--budget`, within a time and a memory the commit states. What `/std`'s heaviest judgment spends is read before and after.

## Verification and retirement

The nest above is refused in place of filling the machine, and the program written as functions is accepted at every size it is today. The specification is retired with the second stage, the decision stating both rules.
