# A stuck form's scan reads each entry in view once

**Not refined yet.** [Every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) holds that a compilation ends in time proportional to what was written plus what the budget counted, and that a question a step asks of its scope is a lookup. Neither holds of a stuck form under an arm: it is put to the entries in view by a scan that takes a turn for every entry it settles and reads every entry again at each turn, and a reading finds the entry's frame again and recounts what the frame holds. So a chain of `n` guards costs the elaborator a cube of `n` in time where what its declaration spends doubles with `n`, and no count the tree keeps sees it. How the scan reads each entry once has no design: its order is the certifier's, which both checkers keep in step, and this waits on one. What follows is what the tree and a scratch build show, and no part of a design.

## What is wrong today

- `put_to_spellings` (`curios-elab/src/reduce.rs`) settles one admitted entry a turn, and each turn passes over every entry in view twice, in `scan_settled` and in `answered`. Past an entry's own height each height keeps or settles its spelling again, so an arm takes turns in the entries in view: `curios`' `tests::growth` guard chain takes about `2n²` turns beside its probes, 4,739 turns at 40 arms, 15,899 at 80 and 57,419 at 160, where it makes 1,659, 3,339 and 6,699 probes (the calls of a span put over `scan_settled` in a scratch build of `e3cee24cf` and of `reduce::refined_reduct`, under `--profile`).
- A reading finds its entry again from its frame's depth and its key. `Context::settled_key` (`curios-elab/src/context/reduction.rs`) asks `Frames::scrutinee_equation`, `Frames::own_bound` and `Frames::spelling`, each of which walks to the frame, and `Frames::equations_held` counts the frame's equations at every asking; `answered` copies every settled entry's key, spelling, threshold and value before it passes over the ones already consulted; and `is_admitted` scans the admitted entries for each entry read.
- The certifier runs the same loop, `put_to_reducts` (`curios-cert/src/certifier/whnf.rs`), over positions in one list, and certifies the chain's declaration at 80 arms in about a third of the time the elaborator's probes take there.
- [A judgment does not pay its scope](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md) is held by counts, and a turn reads no node of a Curios/Core term and spends no unit: `tests::growth` holds the chain's budget and `growth_slopes` its looks, and both double with the arms.

## Known

- At `9e1afb6d9`, where the frames keep the keys an arm sets aside and a pass asks none of them, the chain checks in 0.51 s of user time at 40 arms, 2.19 s at 80 and 14.91 s at 160, the least of three runs each on one machine: a doubling costs over four times, then nearly seven.
- A count of its equations kept by each frame, read where `equations_held` counts them, agreed with the counted one at every asking over the chain in that scratch build, and took under a tenth off its times.
- Every other part of a turn is unmeasured apart: the walks to a frame, the copies `answered` makes, the scan of the admitted entries.

## What peers do

- Each keeps what it rewrites or proves by in an index over heads, so a term is put to the facts its head could meet and not to every one. [Lean 4](https://lean-lang.org/doc/api/Lean/Meta/DiscrTree.html) indexes the simplifier's local proofs in a discrimination tree, as it does its lemmas, with their arguments left out of the key.
- [Isabelle](https://isabelle.in.tum.de/repos/isabelle/file/default/src/Pure/net.ML)'s simplifier keeps its rewrite rules in a discrimination net, each by its left-hand side.
- [Rocq](https://ocaml.org/p/coq-core/8.20.0/src/coq-core.tactics/btermdn.ml.html) looks a goal's hints up in discrimination nets of bounded depth.

## Open

- Whether a height keeps every entry's spelling where it is entered, in one pass, or the scan asks after a settlement only of the spelling it settled; either is the certifier's order too.
- Whether the elaborator holds an entry in view as a position, as the certifier holds an equation, so that a reading finds nothing again.
- Whether a probe reads only the entries its form could meet, by an index over their heads as the peers keep one, in both checkers: today each probe's filter reads every entry in view, which alone is a square of the arms.
- What holds it once it lands: a count of the turns or of the entries read, since a time moves and neither a look nor a unit counts either.

## Verification and retirement

Stated once a design says what the scan reads: the chain's turns at 40, 80 and 160 arms are the count to hold, and the specification is retired with `curios-elab`'s README and the cost decision stating what a probe reads.
