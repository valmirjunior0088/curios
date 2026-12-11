# A step both checkers take alike is stated once

[An independent certifier re-checks what the elaborator accepts](../../design/soundness/an-independent-certifier-re-checks-what-the-elaborator-accepts.md) states a rule twice only where the two checkers read different information, and every step both reductions take alike once, in the layer they share. The tree writes several such steps in each checker, as copies of one text renamed for the checker that holds it: a second statement to keep in step with the first that is no second opinion, since a copy fails where its original does. The copies have drifted once, with nothing saying why.

**Its next step is stage 1, an investigation.**

## What is wrong today

At `9a44fa65b`:

- **A literal's projection.** `slot_of` (`curios-cert/src/certifier/whnf.rs`) is `project_literal` (`curios-core/src/reduce.rs`), which the closed machine and the elaborator call, answering `None` where the original hands the term back.
- **A function's eta.** `step_func` (`curios-cert/src/certifier/whnf.rs`) contracts by `eta_head`'s text (`curios-core/src/reduce.rs`), written again beside its charge.
- **Which call a reduction keeps folded.** `is_call` is one text, with one doc, in `curios-cert/src/certifier/whnf.rs` and `curios-elab/src/reduce.rs`.
- **The forcing of a folded recursive call.** `unfold_rec`, `unfold_rec_apply`, `unfold_rec_proj`, `expose_rec_tail`, `restuck`, `stuck_naming`, `tested`, `scrutinee_read` and `refolded` are each written in both files under one name, the two texts apart by a few lines where they differ at all.
- **A drift in what a probe costs.** The certifier's filter lets go of what it reduced (`ByValue::withholding`), where the elaborator's keeps it (`Frame::filter_windows`), so a probe whose filter reduces a part costs the certifier more, and the two are to cost alike ([A reduction step costs what it builds](../../design/soundness/a-reduction-step-costs-what-it-builds.md)).
- **A drift.** `stuck_naming` counts a reduct that is a bare `Instance` as stuck in the elaborator and not in the certifier, so the two may answer apart on whether an unfolding sticks again, and no comment says which is meant.
- **Comments that defend the copies.** `step_func`'s doc calls itself "the certifier's own statement of the rule", and `Term::mentions_rec_member`'s (`curios-core/src/term.rs`) says the two reducers write their own rules around it.

## Decided

- A step over Core's shapes alone is `curios-core`'s, beside `project_literal` and `eta_head`, and `is_call` is a method beside `Subterm::called_member`. A step that asks its checker something, a reduction, a group's unfolding or the budget, is `curios-analysis`'s, behind `Driver`, as the shared walks are.
- Each checker keeps its own strategy: what it reduces and in what order, and what it reads of its metavariables, its refinements and its case equations, as the decision's rejection of a shared strategy states.
- A copy that differs from its twin is settled before it is shared, by a program each way, and the statement both then call is the one the program shows right.
- A function the certifier's judgment reaches enters the shared layer's roster, `curios-cert/src/tests/shared.rs`, in the commit that shares it.

## Stages

1. **Whether an unfolding that leaves a declaration's name sticks again.** An investigation: whether either checker's reduction hands `restuck` a bare `Instance` naming a member of the group the call is on, and where one does, which answer [the conversion recurrence](../../design/soundness/conversion-recurrence.md) means. It ends with a program the two checkers answer apart, kept as a test both run, and the one statement they then share; or with the reason neither meets such a reduct, and `stuck_naming` written as the certifier's. Check: the test, where there is one, in `curios`'s suites.
2. **Core states the steps over its shapes.** The certifier's projection calls `project_literal`, its eta calls `eta_head`, and `is_call` is Core's; the comments that call two statements deliberate are restated. Check: the tests of `curios-core`, `curios-cert` and `curios-elab`, `curios`'s conversion laws, and `/std`'s images byte for byte.
3. **The forcing of a folded recursive call is shared.** The nine functions are each written once in `curios-analysis`, behind `Driver`, and each checker's reduction calls them. Where the two copies ask their checker different things, the difference is a `Driver` method; where they differ otherwise, it is settled as stage 1 settles `stuck_naming`. Check: as stage 2's, with the suites under `curios-analysis/tests/driven/`.

## Verification and retirement

- No verdict moves: every ticket of the soundness board keeps its verdict, and `/std`'s verdicts, images and emitted modules are equal.
- Each function named above is written once, shown by `rg` over `curios-cert/src` and `curios-elab/src`.
- Then this is deleted, its number left as a gap.
