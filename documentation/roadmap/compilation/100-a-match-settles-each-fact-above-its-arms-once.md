# A match settles each fact above its arms once

[Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md), and each checker settles every case equation in force again at every height a probe asks it at, so a frame of `n` equations — a literal match's catch-all, a chain of guards — settles a square of times and decides a cube, and `/std`'s build pays for it. Its next step is stage 1, a ready fix; stage 2 is a delivery whose bookkeeping is the one question open.

## What is wrong today

- Both checkers keep an equation's reduced spelling for each height past its own a probe asks it at, settled again from its own spelling: the elaborator's `Frame::spellings_again` and `settle` (`curios-elab/src/reduce.rs`), the certifier's `Refinement::again` and `ByValue::settle_refinement`. A settlement again reduces a term already stuck, and each probe it meets puts the stuck form to every equation in view, each read one height down, so one probe at a frame's full height settles every equation at every height beneath it.
- A literal match's catch-all registers one equation for each literal it passed, each a height of its own. Counted at `2788f1aec` from standard input under `--profile`: `/std/Tui/Input/decode`'s `tilde`, 28 literal arms, copied loose over `/std`, settles 406 times and makes 7,308 `decide_bool` calls; `kitty`, 21 literal arms and three guards, 845 and 30,075, 792 of the settlements in its catch-all's frame; and `tilde`'s shape at 40 arms, each arm `Option/some` of a local constructor carrying `Holds(1 <= n)` and `Holds(n <= 35)` over a literal and the catch-all `Option/none()`, 820 and 21,320, one settlement for each pair of an equation and a height above its own.
- The probe that opens `tilde`'s settlements is the elaborator's alone: the catch-all's `Option/none()` is compared with its expected type while its implicit argument is an unsolved metavariable, whose spine names the matched local, so the locals filter (`curios_analysis::could_answer`) admits it for every equation, and every one is settled for a form no equation's spelling is. With the argument written, `Option/none(@Code)`, or with a catch-all that names a parameter, the same match settles nothing. The certifier never meets a metavariable and makes no such probe. `kitty`'s probes are its bounds' and its conversions', which it makes too: written with `Option/none(@Key/Code)`, it still settles 820 times.
- A chain of `code == k` guards, each arm `Code/f(code)` discharging `Holds(1 <= code)` and `Holds(code <= 1000)`, settles 50, 200 and 800 times at 5, 10 and 20 arms, and makes 600, 3,910 and 28,630 `decide_bool` calls: every arm settles each guard above it again at the arm's height, and each settlement asks every guard in view.

## Known

- An equation's spelling at a height differs from its spelling one height down only where the equation between answers a form its reduction probes, or a spelling it reads moved there: the rule the decision above states for every table, a judgment remembered for as long as what it read stands. At `5763feb48` every settlement again of the literal match came back as the spelling it was reduced on from, and all but a tenth of the guard chain's (counted by a note in `settle_at`, in a copy of the tree).
- Lean 4 proves each literal `match` equation once as an instance of its congruence equation, where each proof refuted every preceding alternative ([lean4#16502](https://github.com/leanprover/lean4/pull/16502)), and normalizes a match's values once instead of comparing them pairwise ([lean4#16220](https://github.com/leanprover/lean4/pull/16220)). rustc's incremental compilation keeps a result whose reads are unchanged, marking it green from what it read in the order it read it ([the red-green algorithm](https://rustc-dev-guide.rust-lang.org/queries/incremental-compilation.html)).

## Open

- How a height records what moved there, so that a spelling kept across it is checked against the equation between alone and not against every equation in view.

## Stages

1. **No equation answers an unsolved metavariable.** The elaborator's probe at a stuck reduct passes over a form an unsolved metavariable heads, which is the unifier's to solve and which no equation's spelling is. Check: `tilde`'s shape settles nothing, held by a test, and `/std` builds with each declaration's verdict unchanged.
2. **A settlement kept across a height that moves nothing.** In both checkers, by one rule of `curios-analysis`: an equation's spelling at a height is its spelling one height down where the equation between answers none of the forms its reduction probes and no spelling it read moved there. Check: `kitty`'s shape and the guard chain settle once for each equation and once more for each height that moves it, held by a growth in `curios`'s `tests::growth`; the certifier's `whnf::equation_scope_tests` and the elaborator's settled-again tests still hold; and `/std` builds with each declaration's verdict unchanged.

## Verification and retirement

Retired once stage 2 lands, with `curios-elab`'s README and the certifier's `Refinement::again` stating what a spelling is kept across. The decisions the scan of the equations in view still makes, a square in the arms, are filed then as a specification of their own, since [a judgment does not pay its scope](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md).
