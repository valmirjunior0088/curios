# A step both checkers take alike is stated once

[An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) states a rule twice only where the two checkers read different information, and every step both reductions take alike once, in the layer they share. The tree writes several such steps in each checker, as copies of one text renamed for the checker that holds it: a second statement to keep in step with the first that is no second opinion, since a copy fails where its original does. The steps over Core's shapes alone are stated once: a literal's projection (`project_literal`), a function's eta (`eta_head`) and which call a reduction keeps folded (`Subterm::is_call`).

**Its next step is its one stage, a delivery.**

## What is wrong today

At `e4949c282`:

- **The forcing of a folded recursive call.** `unfold_rec`, `unfold_rec_apply`, `unfold_rec_proj`, `expose_rec_tail`, `restuck`, `stuck_naming`, `tested`, `scrutinee_read` and `refolded` are each written in both files under one name, the two texts apart by a few lines where they differ at all. `stuck_naming` is one text in both: a bare `Instance` the elaborator's once counted as stuck names no member of a group, a member being a `Rec` node's projection, so neither checker's answer read it.
- **A match's dispatch.** `step_match` (`curios-cert/src/certifier/whnf.rs`) takes a dispatch's arm at a literal or a successor floor by its own text, where `switch_arm` (`curios-core/src/reduce.rs`) states the rule for the closed machine and the elaborator's `reduce_match`.
- **A drift in what a probe costs.** The certifier's filter lets go of what it reduced (`ByValue::withholding`), where the elaborator's keeps it (`Frame::filter_windows`), so a probe whose filter reduces a part costs the certifier more, and the two are to cost alike ([A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md)).

## Decided

- A step over Core's shapes alone is `curios-core`'s, beside `project_literal` and `eta_head`, and `is_call` is a method beside `Subterm::called_member`. A step that asks its checker something, a reduction, a group's unfolding or the budget, is `curios-analysis`'s, behind `Driver`, as the shared walks are.
- Each checker keeps its own strategy: what it reduces and in what order, and what it reads of its metavariables, its refinements and its case equations, as the decision's rejection of a shared strategy states.
- A copy that differs from its twin is settled before it is shared, by a program each way, and the statement both then call is the one the program shows right.
- A function the certifier's judgment reaches enters the shared layer's roster, `curios-cert/src/tests/shared.rs`, in the commit that shares it.

## Stages

1. **The forcing of a folded recursive call is shared, and a dispatch's arm.** The nine functions are each written once in `curios-analysis`, behind `Driver`, and each checker's reduction calls them; the certifier's dispatch calls `switch_arm`. Where the two copies ask their checker different things, the difference is a `Driver` method; where they differ otherwise, it is settled by a program each way, as the decisions above state. Check: the tests of `curios-core`, `curios-cert` and `curios-elab`, `curios`'s conversion laws, `/std`'s images byte for byte, and the suites under `curios-analysis/tests/driven/`.

## Verification and retirement

- No verdict moves: every ticket of the soundness board keeps its verdict, and `/std`'s verdicts, images and emitted modules are equal.
- Each function named above is written once, shown by `rg` over `curios-cert/src` and `curios-elab/src`.
- Then this is deleted, its number left as a gap.
